;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Capture the core: two teams of the crew on a battle ground, ./arena.inc, each
; with a glowing core on the pad of its base. A robot that comes to the other
; side's core picks it up, and has half its health back for that, and scores as it
; brings it over its own start line: the core is back on its pad and it is whole
; again. One that is shot down leaves it where it is, and there it stays till
; another of its side takes it on, so a side gains ground by it; one that goes over
; the edge loses it, back to its pad. The first side to so many has the match, and
; there is another.
;
; A Soldier is a Runner, ./runner.inc, that has no course but where it is to go,
; and finds its own way there, (. arena :route); it gets up where it falls, and
; one that is done for is back at its own place on its side's start line, whole.
;
; What each is to do is a rule and not learnt: the two quickest of a side attack,
; the two that can take the most defend, going round where their core is and at any
; that comes near it, and the others go with those who attack, by a way of their own. One
; that is badly hurt goes for the nearest charge pack there is, ./packs.inc, but not
; with a core. Battle is a Squad to who shows it and who fights it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")
(import "./runner.inc")
(import "./ways.inc")
(import "./drone.inc")

;what one of a side is to do
(enums +duty 0
	(enum attack escort defend))
;a core: where it is, who has it, the number of a robot, or :nil, and is it at home
(enums +core 0
	(enum at by home))
;what a match is at: at its start lines, on, and won
(enums +bout 0
	(enum ready on over))
;what has come of a match since it was last asked, (what side which) each
(enums +news 0
	(enum taken dropped returned scored won))

;who there is to be picked for a side, (teams-draft), a (kind weapons) each, their
;weapons chosen to make those of a class even
(defq +draft_first `'(
		(,+crew_worker (,+weapon_twin)) (,+crew_stilts (,+weapon_light)) (,+crew_crab (,+weapon_twin)) (,+crew_half (,+weapon_lance)) (,+crew_bruiser (,+weapon_missiles)) (,+crew_tracker (,+weapon_cannon))
		(,+crew_hound (,+weapon_light ,+weapon_light)) (,+crew_trike (,+weapon_pod)) (,+crew_roller (,+weapon_light)) (,+crew_buggy (,+weapon_lance)) (,+crew_launcher (,+weapon_pod ,+weapon_pod)) (,+crew_brawler (,+weapon_cannon ,+weapon_pod)))
	;how many a side is, by the grade, and to how many a match is played
	+team_sizes ''(6 6 8 8 10 10 12 12) +bout_goal 3)

;module
(env-push)

;the places of a side on its start line: how far along its base's square the first
;row is, how far apart they are to a side, how far back the next one is, and how many
;a row is, of a side of no more than so many and of a larger one
(defq +line_first (n2d 5.9) +line_side (n2d 1.9) +line_back (n2d 2.1) +line_abreast 3 +line_few 6 +line_wide 4
	;where the line itself is, on from the middle of that square
	+line_at (n2d 2.95)
	;how far to a side of the middle of its share of the ground a drone starts, the
	;least and the most, and of a robot it goes to; and how long it stays there
	;first, seconds
	+start_side ''(0.0 4.0) +about_side ''(2.0 6.0) +start_long ''(3.0 7.0)
	;how long they stand there, and how long who won is on show, seconds
	+ready_secs +double_3 +over_secs +double_8
	;how near a core one is to come to take it, as it may lie to a side of the way;
	;how much of what it can take the one that takes it has back; and how high it
	;rides over that one
	+core_near (n2d 2.5) +core_mends +double_1/2 +core_rides (n2d 0.75) +core_up (n2d 0.35)
	;how much more a way along a lane may cost one than another, so they spread
	+likes_most (n2d 0.7)
	;how near what it goes to one is there, or the end of its way
	+there_near (n2d 1.2)
	;how often it is in trouble at one square before it goes another way, and before
	;it is given up there: it burns, and is back on its start line
	+foiled_most 2 +given_up 4
	;one in how many of a side attack, and one in how many defend, and at least so many
	+duty_of 3 +duty_least 2
	;how hurt one goes for a charge pack, 0 to 1
	+charge_hurt (n2d 0.55)
	;round what nodes those who defend go, from their base's, one toward the other
	;side's a row on; how far from their pad one of the others is theirs to go at, and
	;how near one need be come to
	+rounds ''((0 1) (1 1) (1 0) (0 0) (-1 0) (-1 1)) +round_far (n2d 22) +round_near +double_6
	;how long one is where it was to go before it stands, seconds
	+there_long +double_1/2
	;how many times what it can take in a race one can in a battle, where the most of
	;the guns there are may be on it; and how long it is gone once it has blown up,
	;seconds, so that a side that has won a fight has a while of the good of it
	+tough (n2d 4.5) +away_long +double_6
	;how much is kept of what has come of a match, if none asks for it, (. battle :news)
	+news_most 32)

(defun ground-dist (a b)
	; (ground-dist a b) -> double
	;how far from each other two places are over the ground
	(vec-length (doubles (- (first a) (first b)) +double_0 (- (third a) (third b)))))
;module

(defun teams-draft (name grade &optional pool)
	; (teams-draft name grade [pool]) -> (((kind weapons) ...) ((kind weapons) ...))
	;the two sides, as many each as is the grade's, picked by turns from a pool, all of
	;+draft_first if not said, the one and then the other: who is first, and in what order they go, is the
	;name's. Two of a class that are near of a weight go one after the other, so the
	;sides are near of a weight, and each has as many of a class. Once all are gone
	;they are all there again, and who was second is first, so neither side has two
	;alike till it has all there are
	(defq state (rnd-name-seed (cat "draft " name)) some-of (lambda (n) (bind '(r s) (rnd-next state)) (setq state s) (n2i (* r (n2d n))))
		mix (lambda (them)
			(defq out (list))
			(while (nempty? them)
				(defq i (some-of (length them)))
				(push out (elem-get them i))
				(setq them (erase them i (inc i))))
			out)
		order (apply (const cat) (mix (apply (const cat) (map (lambda (class)
			(map mix (partition (sort (filter (# (= (elem-get +crew_class (first %0)) class)) (ifn pool +draft_first)) (# (if (< (crew-weight (first %0)) (crew-weight (first %1))) -1 1))) 2)))
			(list +class_light +class_medium +class_heavy)))))
		;an odd many of them comes round to the other side by itself
		again (if (even? (length order)) 1 0) one (some-of 2) teams (list (list) (list)))
	(times (* 2 (elem-get +team_sizes grade))
		(push (elem-get teams (% (+ (!) one (* again (/ (!) (length order)))) 2)) (elem-get order (% (!) (length order)))))
	teams)

(defclass Soldier (arena kind weapons side place many) (Runner (. arena :path (list (elem-get (get :bases arena) side))) kind weapons side (get :solids arena))
	; (Soldier arena kind weapons side place many) -> soldier
	;one of the crew of a +side of so many on a battle ground, with its place on the
	;start line
	(def this :arena arena :slot place :abreast (if (> many +line_few) +line_wide +line_abreast) :goal :nil :to :nil :there :nil :round 0 :job +duty_attack :likes :nil :shut (list) :full (* +tough (elem-get +crew_armour kind)) :away +away_long :asked +told_stand :beat (* place (/ (length +rounds) 2)) :held +double_0)

	(defmethod :tell (told)
		; (. soldier :tell told) -> soldier
		(def this :asked told)
		(.super this :tell told))

	(defmethod :line ()
		; (. soldier :line) -> (at look)
		;its place on the start line, and the way it is to look
		(raise :arena :side :slot :abreast)
		(defq base (. arena :at (elem-get (get :bases arena) side)) model (piece-model base)
			at (mat4x4-vec4-mul model (doubles (* +line_side (- (n2d (% slot abreast)) (/ (n2d (dec abreast)) +double_2))) +double_0 (- +line_first (* +line_back (n2d (/ slot abreast)))) +double_1))
			on (mat4x4-vec4-mul model (doubles +double_0 +double_0 +double_1 +double_0)))
		(list (slice at 0 3) (slice on 0 3)))

	(defmethod :way (route far)
		; (. soldier :way route far) -> soldier
		;another way to go, so far along it by now, and nothing of it changed but that
		(raise :arena :mind)
		(bind '(rows solids) (. arena :rows route))
		(mind-route mind rows solids far)
		(def this :course route :far far :best far :stuck +double_0)
		this)

	(defmethod :start ()
		; (. soldier :start) -> soldier
		;whole, and at its own place on the start line, where it looks out
		(raise :arena :slot)
		(bind '(at look) (. this :line))
		(bind '(route far) (. arena :route at look (nums-add at (nums-scale look +piece_long))))
		(. (. this :way route far) :put far (nums-dot (nums-sub at (course-at route far)) (doubles (third look) +double_0 (neg (first look)))))
		(def this :off :nil :goal :nil :there :nil :shut (list) :troubles (pmap)
			;each time by a way that it likes for itself
			:likes (map! (# (+ +double_1 (* +likes_most (rnd-unit)))) '() 0 (get :across arena)))
		(. this :mend)
		this)

	(defmethod :head (to)
		; (. soldier :head to) -> soldier
		;asked to go to a place by the best way there is. What is in the square it is
		;on its way to is on its way
		(raise :arena :goal :likes :shut :there)
		(defq square (. arena :square to))
		(unless (and goal (every (const =) square goal))
			(bind '(route far) (. arena :route (. this :place) (third (quat-axes (. (get :world this) :turn 0))) to likes shut))
			(. this :way route far)
			(setq there :nil)
			(def this :goal square))
		(def this :there there :to to)
		this)

	(defmethod :gains? (spot)
		; (. soldier :gains? spot) -> :t | :nil
		;is one of the places it stood at nearer to where it is to go than it is now: one
		;that has a core came there from its own side
		(defq to (get :to this))
		(and to (< (ground-dist (first spot) to) (ground-dist (. this :place) to))))

	(defmethod :bid (dt ends)
		; (. soldier :bid dt ends) -> soldier
		;where it was to go it stands, if it is not soon asked to go on
		(def this :held (if (get :there this) (+ (get :held this) dt) +double_0))
		(def this :told (if (and (> (get :held this) +there_long) (= (get :asked this) +told_walk)) +told_stand (get :asked this)))
		(.super this :bid dt ends))

	(defmethod :on (dt mates ends)
		; (. soldier :on dt mates ends) -> soldier
		;what comes of a step of dt, for one that is there: it is helped where it is in trouble, (:recover), and
		;goes another way if it is again in trouble there; and one that has blown up is
		;back on the start line
		(bind '(& & & told & mended) (get :order this))
		(. this :moved dt)
		(raise :course :arena :far :best :waits :down :stuck :falls :helped :shut :there)
		(defq long (course-long course) to :nil again :nil fell (> down +fallen_most) goes (and (= told +told_walk) (nor waits there)))
		(setq stuck (if (or (not goes) (> far (+ best +double_1/4))) +double_0 (+ stuck dt)) best (if (= stuck +double_0) (max best far) best)
			;it holds where it was to go
			there (or there (>= far (- long +there_near)) (and (get :to this) (< (ground-dist (. this :place) (get :to this)) +there_near))))
		(cond
			(mended
				;off the edge of it, back on where the way is
				(def this :off :nil :goal :nil)
				(setq to far))
			((or fell (> stuck +stuck_most))
				(if fell (++ falls) (++ helped))
				(setq again :t)))
		(lower :best :stuck :falls :helped :there)
		(cond
			((and ends (not mended)) (. this :start))
			(to (. this :put to :nil (. this :others mates))
				(def this :goal :nil))
			(again
				(defq square (. arena :key (elem-get course (min (dec (length course)) (n2i (/ far +piece_long))))))
				(defq many (. this :recover fell square))
				(if (= many +foiled_most) (push shut square))
				(if (>= many +given_up) (. this :hit (. this :place) (const (doubles +double_0 +double_0 +double_0)) (get :armour this)))
				(def this :goal :nil)
				(if (get :to this) (. this :head (get :to this))))
			((and goes (= down +double_0) (< stuck +spot_sure) (= (get :wreck this) +double_0)) (. this :note)))
		this)
)

(defclass Battle (arena teams &optional goal) :nil
	; (Battle arena teams [goal]) -> battle
	;the match of two sides, (kind weapons) of each, each side's a +side, the first
	;to so many cores
	(def this :arena arena)
	(def this :goal (ifn goal +bout_goal) :number 0 :packs :nil :scores (list 0 0) :wins (list 0 0) :events (list) :stage +bout_ready :left +ready_secs :clock +double_0 :told +told_walk :turn 0
		:cores (map! (lambda () (list (. this :pad (!)) :nil :t)) '() 0 (length teams))
		:runners (apply (const cat) (map (lambda (team)
			(defq side (!))
			(map (lambda ((kind weapons)) (task-slice) (Soldier arena kind weapons side (!) (length team))) team)) teams)))
	(. this :jobs)
	(. this :again)

	(defmethod :base (side)
		; (. battle :base side) -> piece
		;the square of a side's base, as it is laid
		(raise :arena)
		(. arena :at (elem-get (get :bases arena) side)))

	(defmethod :pad (side)
		; (. battle :pad side) -> doubles
		;where a side's core is kept
		(piece-middle (. this :base side)))

	(defmethod :side (side)
		; (. battle :side side) -> (num ...)
		;the numbers of the robots of a side
		(filter (const identity) (map (# (if (= (get :side %0) side) (!))) (get :runners this))))

	(defmethod :jobs ()
		; (. battle :jobs) -> battle
		;who does what: the quickest attack, and of the rest the toughest defend
		(raise :runners)
		(each (lambda (side)
				(defq ours (. this :side side) many (max +duty_least (/ (inc (length ours)) +duty_of)) quick (sort (cat ours) (# (if (> (elem-get (doubles-of (crew-plan (get :kind (elem-get runners %0)))) +plan_quick) (elem-get (doubles-of (crew-plan (get :kind (elem-get runners %1)))) +plan_quick)) -1 1)))
					some-of (# (slice %0 0 (min many (length %0)))) rest_of (sort (slice quick (min many (length quick)) -1) (# (if (> (elem-get +crew_armour (get :kind (elem-get runners %0))) (elem-get +crew_armour (get :kind (elem-get runners %1)))) -1 1))))
				(each (# (def (elem-get runners %0) :job (cond ((find %0 (some-of quick)) +duty_attack) ((find %0 (some-of rest_of)) +duty_defend) (+duty_escort)))) quick))
			(list +side_ours +side_theirs))
		this)

	(defmethod :again ()
		; (. battle :again) -> battle
		;another match, all of them at their start lines, fresh
		(raise :runners :number)
		(each (# (. (. %0 :fresh) :start)) runners)
		(times (length (get :cores this)) (. this :home (!)))
		(def this :number (inc number) :scores (list 0 0) :stage +bout_ready :left +ready_secs :clock +double_0)
		this)

	(defmethod :home (side)
		; (. battle :home side) -> battle
		;a side's core back on its pad
		(elem-set (get :cores this) side (list (. this :pad side) :nil :t))
		this)

	(defmethod :say (what side by)
		; (. battle :say what side by) -> battle
		;a +news of a side's core or its score, and by whom, kept for (:news)
		(raise :events)
		(push events (list what side by))
		(if (> (length events) +news_most) (def this :events (slice events 1 -1)))
		this)

	(defmethod :news ()
		; (. battle :news) -> ((what side which) ...)
		;what has come of it since this was last asked, the last +news_most of it, a
		;+news each, whose core or whose score, and by whom
		(defq events (get :events this))
		(def this :events (list))
		events)

	(defmethod :tell (told)
		; (. battle :tell told) -> battle
		;what they are asked to do; none walks but while a match is on
		(def this :told told)
		(each (# (. %0 :tell (if (and (= told +told_walk) (/= (get :stage this) +bout_on)) +told_stand told))) (get :runners this))
		this)

	(defmethod :under (eye way slack)
		; (. battle :under eye way slack) -> :nil | num
		;as (. squad :under)
		(squad-under (get :runners this) eye way slack))

	(defmethod :core_at (side)
		; (. battle :core_at side) -> doubles
		;where a side's core is on the ground, or who has it is
		(bind '(at by &ignore) (elem-get (get :cores this) side))
		(if by (. (elem-get (get :runners this) by) :place) at))

	(defmethod :spots ()
		; (. battle :spots) -> (at at)
		;where each core is, over the ground or over who has it
		(raise :runners)
		(map (lambda ((at by home)) (if by (nums-add (. (elem-get runners by) :place) (const (doubles +double_0 +core_rides +double_0))) (nums-add at (const (doubles +double_0 +core_up +double_0))))) (get :cores this)))

	(defmethod :doing (which)
		; (. battle :doing which) -> str
		;what one of them is at, in a word
		(raise :runners :cores)
		(defq me (elem-get runners which))
		(cond
			((/= (get :wreck me) +double_0) "down")
			((some (lambda ((at by &ignore)) (eql by which)) cores) "has it!")
			((elem-get '("attack" "escort" "defend") (get :job me)))))

	(defmethod :text ()
		; (. battle :text) -> str
		;how it goes, in a few words
		(raise :scores :cores :stage :goal :wins)
		(cat "blue " (str (first scores)) " red " (str (second scores)) " of " (str goal) ", "
			;the matches each has won, once there is one
			(if (every (const (# (= %0 0))) wins) "" (cat "matches " (str (first wins)) " to " (str (second wins)) ", "))
			(cond
				((= stage +bout_ready) "ready, ")
				((= stage +bout_over) (cat (if (>= (first scores) goal) "blue" "red") " has won, "))
				((apply (const cat) (cat '("") (map (lambda ((at by home) whose) (cond (by (cat whose "'s is taken, ")) (home "") ((cat whose "'s lies about, ")))) cores '("blue" "red"))))))))

	(defmethod :orders (which)
		; (. battle :orders which) -> doubles
		;where one of them is to go now
		(raise :runners :cores :arena :packs)
		(defq me (elem-get runners which) side (get :side me) other (other-side side) job (get :job me) at (. me :place))
		(bind '(& has &ignore) (elem-get cores side))
		(bind '(& carrier &ignore) (elem-get cores other))
		(cond
			;home with it
			((eql carrier which) (. this :pad side))
			((and packs (> (. me :hurt) +charge_hurt) (nempty? (defq spots (. packs :spots))))
				(first (sort (cat spots) (# (if (< (ground-dist %0 at) (ground-dist %1 at)) -1 1)))))
			;its own core carried off, those who defend are after it, and one of the others:
			;who attacks, if it has the other's, that they stay by, or who goes with
			;them if it has not
			((and has (/= job (if carrier +duty_escort +duty_attack))) (. this :core_at side))
			((= job +duty_defend)
				;at the nearest of the others that is near its core, on its pad or where it
				;lies, but not on top of it, else on round that, never still: a gun is turned by who has it, and none can
				;shoot through its own head
				(defq kept (first (elem-get cores side)) near :nil least +round_far)
				(each (# (and (/= (get :side %0) side) (= (get :wreck %0) +double_0) (< (ground-dist (. %0 :place) kept) +round_far)
					(< +round_near (defq far (ground-dist (. %0 :place) at)) least)
					(setq near %0 least far))) runners)
				(cond
					(near (. near :place))
					(:t (if (get :there me) (def me :round (inc (get :round me))))
						(bind '(across on) (elem-get +rounds (% (get :round me) (length +rounds))))
						(defq nodes (get :nodes arena) across_all (get :across arena) node (graph-nearest nodes kept) on_grid (# (max 0 (min (dec %1) %0))))
						(graph-place nodes (+ (on_grid (+ (% node across_all) across) across_all)
							(* across_all (on_grid (+ (/ node across_all) (if (= side +side_ours) on (neg on))) (get :along arena))))))))
			;with one who has it, or after it
			((. this :core_at other))))

	(defmethod :step (dt)
		; (. battle :step dt) -> battle
		(. (. this :ask dt) :take)
		this)

	(defmethod :ask (dt)
		; (. battle :ask dt) -> battle
		;all of them on by dt, each met by the nearest of the others; one of them
		;after another is asked again where it is to go; and what comes of it is (:take)'s
		(raise :runners :stage :left :clock :turn :told)
		(cond
			((/= told +told_walk))
			((= stage +bout_on)
				(setq clock (+ clock dt))
				(defq me (elem-get runners turn))
				(when (= (get :wreck me) +double_0)
					(. me :head (. this :orders turn)))
				(setq turn (% (inc turn) (length runners))))
			((<= (setq left (- left dt)) +double_0)
				(cond
					((= stage +bout_over) (. this :again) (setq stage +bout_ready left +ready_secs clock +double_0))
					((setq stage +bout_on)))
				(def this :stage stage)
				(. this :tell told)))
		(lower :stage :left :clock :turn)
		(defq there (filter (# (not (. %0 :gone?))) runners))
		(if (nempty? there) (squad-meet (map (# (get :mind %0)) there) (map (# (get :world %0)) there) :t))
		(each (# (. %0 :wait there)) there)
		(squad-ask this runners there dt)
		this)

	(defmethod :take ()
		; (. battle :take) -> :nil | dt
		;what came of that, and then the cores
		(when (defq dt (squad-take this (get :runners this)))
			(if (= (get :stage this) +bout_on) (. this :cores_on))
			dt))

	(defmethod :drop (side)
		; (. battle :drop side) -> battle
		;a side's core let go of by the one who has it: shot down, it lies where that one
		;is till it is taken; off the edge of the ground, it is back on its pad
		(raise :arena :cores :runners)
		(defq by (second (elem-get cores side)) runner (elem-get runners by) at (. runner :place))
		(bind '(east north) (. arena :square at))
		(defq piece (. arena :piece east north) line (list piece))
		(cond
			((or (get :off runner) (not piece))
				(. this :say +news_returned side by)
				(. this :home side))
			(:t (. this :say +news_dropped side by)
				;on the floor of the way there, or what is over that it was on
				(elem-set cores side (list (doubles (first at) (max (second (course-at line (. arena :along line at)))
					(- (second at) (elem-get (nums-convert (crew-plan (get :kind runner)) (doubles)) +plan_up))) (third at)) :nil :nil))))
		this)

	(defmethod :over? (side at)
		; (. battle :over? side at) -> :t | :nil
		;is a place in a side's base, over its start line or behind that
		(defq base (. this :base side) on (mat4x4-vec4-mul (piece-model base) (const (doubles +double_0 +double_0 +double_1 +double_0))))
		(and (every (const =) (. (get :arena this) :square at) (slice base +piece_east (inc +piece_north)))
			(<= (nums-dot (nums-sub at (piece-middle base)) (slice on 0 3)) +line_at)))

	(defmethod :cores_on ()
		; (. battle :cores_on) -> battle
		;what becomes of each core: picked up, dropped, put back and brought over the line
		(raise :runners :cores :scores :goal :wins)
		(each! (lambda ()
			(defq side (!) other (other-side side))
			(bind '(at by &ignore) (elem-get cores side))
			(cond
				(by (defq runner (elem-get runners by))
					(cond
						((/= (get :wreck runner) +double_0) (. this :drop side))
						((. this :over? other (. runner :place))
							(elem-set scores other (inc (elem-get scores other)))
							(. this :say +news_scored other by)
							(. this :home side)
							;it is whole again for that
							(. runner :mend)
							(def runner :goal :nil)
							(when (>= (elem-get scores other) goal)
								(elem-set wins other (inc (elem-get wins other)))
								(. this :say +news_won other by)
								(def this :stage +bout_over :left +over_secs)
								(each (# (. %0 :tell +told_stand)) runners)))))
				;none of its own side can put it back
				((defq near (some (# (and (= (get :wreck %0) +double_0) (/= (get :side %0) side) (< (ground-dist (. %0 :place) at) +core_near) (!))) runners))
					(. this :say +news_taken side near)
					(elem-set cores side (list at near :nil))
					(. (elem-get runners near) :charge +core_mends)
					(def (elem-get runners near) :goal :nil :there :nil))))
			'() 0 (length cores))
		this)
)

(defclass Swarm (arena seed) (Drones (get :pieces arena) seed +side_wild (arena-lamps (get :pieces arena)))
	; (Swarm arena seed) -> swarm
	;the drones of a battle ground, no side's: spread over all of it as a battle
	;starts, and from there on each about one of the robots or another, wherever
	;that is
	(def this :arena arena :mates (list))

	(defmethod :step (dt far mates)
		; (. swarm :step dt far mates) -> swarm
		(def this :mates mates)
		(.super this :step dt far mates))

	(defmethod :new (far)
		; (. swarm :new far) -> flier
		;there from the first as a battle starts, over its own share of the
		;ground; one that is for another comes in from far off
		(defq flier (.super this :new far))
		(when (empty? (get :mates this))
			(elem-set flier +flier_at (cat (elem-get flier +flier_to)))
			(elem-set flier +flier_vel (cat +doubles_zero3))
			(elem-set flier +flier_flight +flight_hold)
			(elem-set flier +flier_left (. this :chance +start_long)))
		flier)

	(defmethod :share (which)
		; (. swarm :share which) -> doubles
		;the middle of a drone's share of the ground, of as many as there are to
		;be: the ground cut in as many lengths from the one base to the other, and
		;the drones to the one side of it and the other by turns
		(raise :arena)
		(defq over_it (lambda (nodes part) (* +double_2 +piece_long (n2d (dec nodes)) part))
			at (doubles (over_it (get :across arena) (if (even? which) +double_1/4 (const (n2d 0.75)))) +double_0
				(over_it (get :along arena) (/ (+ (n2d which) +double_1/2) (n2d (max 1 (get :wanted this)))))))
		;as high as the nearest node is
		(bind '(east north) (map (# (/ (inc %0) 2)) (. arena :square at)))
		(elem-set at 1 (second (piece-middle (. arena :at (+ (* north (get :across arena)) east))))))

	(defmethod :place (far)
		; (. swarm :place far) -> doubles
		(raise :mates)
		(defq start (empty? mates) round (. this :chance '(0.0 6.2832)) off (. this :chance (if start +start_side +about_side))
			at (if start (. this :share (length (get :fliers this))) (elem-get mates (n2i (. this :chance (list 0 (length mates)))))))
		(nums-add at (doubles (* off (sin round)) (. this :chance '(1.8 3.8)) (* off (cos round)))))
)

;module
(export-symbols '(teams-draft ground-dist))
(export-classes '(Soldier Battle Swarm))
(env-pop)
