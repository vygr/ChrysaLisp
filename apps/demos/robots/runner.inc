;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Runner, a robot on a course: one of ./crew.inc's, that goes along it by its
; mind, ./mind.inc's, and is put back on its feet where it falls, and helped to
; the next square where it gets no further; and that takes so many hits, goes
; limp as it burns, blows up, and is back at the start, whole. Squad, some of them on the one
; course, that see and meet each other.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/view.inc")
(import "./mind.inc")
(import "./droid.inc")

;what a robot is told to do
(enums +told 0
	(enum walk stand limp))

;module
(env-push)

;how long its motors take to come up, seconds; how upright it is, 1
;all of it, or it has fallen, and how far under the floor; how long it lies
;there; how long it may get no further, and how often it may fall at one
;square, before it is helped to the next; how high over the floor it is put
(defq +firm_rate +double_1 +firm_least (n2d 0.08)
	+upright_least (n2d 0.35) +fallen_deep (n2d 0.9) +fallen_most (n2d 1.2) +stuck_most (n2d 7) +tries_most 2 +put_up (n2d 0.05)
	;those of a squad are put so many abreast: how far to a side each is of the next, and
	;how far apart along the course those one behind another are, each a little behind
	;the one beside it, so that all are clear of each other
	+squad_side (n2d 1.25) +squad_abreast 3 +squad_apart (n2d 1.7)
	;how far from its middle one is to be pointed at
	+robot_big (n2d 0.7)
	;and how near its middle a shot is to come to hit it
	+robot_struck (n2d 0.35)
	;how long one that has taken all it can burns before it blows up, and how
	;long there is none of it then, before it is back at the start
	+wreck_long (n2d 1.8) +gone_long (n2d 2.2)
	;where one is put back, off the middle, the first of them that is clear of its
	;mates, or that which is furthest from them; and how far off they are then
	+put_sides ''(0.0 -1.1 1.1) +put_clear (n2d 1.3)
	;how far its head turns and how quickly, radians, how much it nods and how
	;often, and how far it hangs; and how fast its beacon goes round
	+look_most (n2d 0.7) +look_rate (n2d 5) +nod_most (n2d 0.05) +nod_rate (n2d 11.3) +nod_down (n2d 0.55) +beacon_rate (n2d 3.6))

(defclass Runner (course kind &optional weapons) :nil
	; (Runner course kind [weapons]) -> runner
	;one of the crew, a +crew, with a +weapon in each of its places, or its own,
	;(crew-fitted), for a course, a list of ./course.inc's pieces, to be put on it
	(defq fitted (crew-fitted kind weapons))
	(def this :course course :kind kind :rig (droid-rig kind fitted) :gunners (map (const Gunner) (crew-batteries kind fitted)) :armour (elem-get +crew_armour kind) :wreck +double_0 :blown :nil :world (. (Jointed) :solids (course-solids course)) :mind (mind-make kind course (robot-net kind)) :robot :nil :told +told_walk
		:far +double_0 :best +double_0 :clock +double_0 :firm +double_1 :down +double_0 :stuck +double_0 :falls 0 :tries 0 :helped 0 :look +double_0 :nod +double_0
		;how often it has been round, how long it has been on this one, and what the
		;last and the best took, seconds, 0 for none yet
		:laps 0 :lap_time +double_0 :lap_last +double_0 :lap_best +double_0)

	(defmethod :put (far &optional side mates)
		; (. runner :put far [side mates]) -> runner
		;set on its feet so far along the course, the way it goes, in its middle
		;or so far to its left, or where it is clear of mates, their places
		(raise :course :kind :world :mind)
		(mind-put mind far)
		(defq at (course-at course far) ahead (nums-sub (course-at course (+ far +double_1/10)) at)
			round (atan2 (first ahead) (third ahead)))
		(if mates (setq side (last (reduce (lambda (best side)
				(defq side (n2d side) to (nums-add at (doubles (* side (cos round)) +double_0 (neg (* side (sin round)))))
					off (reduce (# (min %0 (vec-dist to %1))) mates +put_clear))
				(if (> off (first best)) (list off side) best)) +put_sides (list +double_-1 +double_0)))))
		(if side (setq at (nums-add at (doubles (* side (cos round)) +double_0 (neg (* side (sin round)))))))
		(. world :clear)
		(def this :robot (robot-make world kind (nums-add at (const (doubles +double_0 +put_up +double_0)))
				(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) round))
			:far far :best far :down +double_0 :stuck +double_0 :firm +double_1)
		(robot-mate world)
		this)

	(defmethod :tell (told)
		; (. runner :tell told) -> runner
		(def this :told told :stuck +double_0)
		this)

	(defmethod :shove (push)
		; (. runner :shove push) -> runner
		;its body hit, newton seconds, in the world
		(. (get :world this) :kick 0 push)
		this)

	(defmethod :place () (. (get :world this) :place 0))

	(defmethod :pose ()
		; (. runner :pose) -> rig
		;its bones as it is now: its head to where it is steered, and nodding
		;as it goes, or hung as it lies or is limp, and its beacon going
		;round, each of a squad at a place of its own
		(raise :rig :world :robot :look :nod :clock :kind)
		(droid-pose rig world robot look nod (+ (* clock +beacon_rate) (n2d kind)) (map (# (get :battery %0)) (get :gunners this))))

	(defmethod :target ()
		; (. runner :target) -> :nil | (at vel radius)
		;as what shoots at it has it, and nothing does at one that is done for
		(defq world (get :world this))
		(if (= (get :wreck this) +double_0) (list (. world :place 0) (. world :vel 0) +robot_struck)))

	(defmethod :hit (at push harm)
		; (. runner :hit at push harm) -> :t | :nil
		;hit at a place, newton seconds, by so much harm, 1 a light gun's shot, and
		;is that the end of it: it goes limp, burns, and blows up, (:step)
		(raise :armour :wreck)
		(. (get :world this) :kick 0 push at)
		(defq ends (and (= wreck +double_0) (<= (setq armour (max +double_0 (- armour harm))) +double_0)))
		(if ends (setq wreck (const (+ +wreck_long +gone_long))))
		(lower :armour :wreck)
		ends)

	(defmethod :mend ()
		; (. runner :mend) -> :t | :nil
		;whole again, one that burns as well, and was it hurt; none of it is there
		;to be mended once it has blown up
		(when (and (not (. this :gone?)) (> (. this :hurt) +double_0))
			(def this :armour (elem-get +crew_armour (get :kind this)) :wreck +double_0)
			:t))

	(defmethod :fresh ()
		; (. runner :fresh) -> runner
		;whole, as for a new race: all it had done forgotten. It is still to be put
		(def this :armour (elem-get +crew_armour (get :kind this)) :wreck +double_0 :blown :nil :falls 0 :tries 0 :helped 0
			:laps 0 :lap_time +double_0 :lap_last +double_0 :lap_best +double_0)
		this)

	(defmethod :gone? ()
		; (. runner :gone?) -> :t | :nil
		;has it blown up, and is not back yet: it is not to be seen or met, and its
		;place is where it did
		(< +double_0 (get :wreck this) +gone_long))

	(defmethod :hurt ()
		; (. runner :hurt) -> double
		;how much of what it can take it has, 0 whole to 1 done for
		(- +double_1 (/ (get :armour this) (elem-get +crew_armour (get :kind this)))))

	(defmethod :shoot (dt targets world)
		; (. runner :shoot dt targets world) -> ((weapon ((at way mark) ...)) ...)
		;its guns on by dt, and the shots each fires, each of which kicks it; none
		;while it is limp, or done for
		(defq own (get :world this))
		(if (or (= (get :told this) +told_limp) (/= (get :wreck this) +double_0)) (list)
			(map (lambda (gunner)
					(defq weapon (get :weapon gunner) kick (elem-get (elem-get +weapons weapon) +gun_kick)
						fired (. gunner :step dt (. own :place 0) (. own :turn 0) targets world))
					(each (# (. own :kick 0 (nums-scale (second %0) (neg kick)) (first %0))) fired)
					(list weapon fired))
				(get :gunners this))))

	(defmethod :step (dt &optional mates)
		; (. runner :step dt [mates]) -> runner
		;on by dt, among mates, their places; :blown is where it blew up in this
		;step, or :nil
		(defq was (get :wreck this) wreck (max +double_0 (- was dt)))
		(def this :lap_time (+ (get :lap_time this) dt) :wreck wreck :blown (and (>= was +gone_long) (< wreck +gone_long) (. this :place)))
		(if (. this :gone?) this (. this :on dt mates (and (> was +double_0) (= wreck +double_0)))))

	(defmethod :on (dt mates ends)
		; (. runner :on dt mates ends) -> runner
		;on by dt, one that is there: limp if it burns, and if that ends, and it has
		;been gone, back at the start, whole
		(raise :wreck :laps :lap_time :lap_last :lap_best :course :world :mind :robot :told :far :best :clock :firm :down :stuck :falls :tries :helped :look :nod)
		(setq clock (+ clock dt))
		(if (or ends (> wreck +double_0)) (setq told +told_limp))
		(if (= told +told_limp) (progn (robot-limp world robot) (setq firm +double_0))
			(setq firm (min +double_1 (+ firm (* dt +firm_rate)))))
		(mind-on mind world robot dt (if (= told +told_walk) +double_1 +double_0) (if (/= told +told_limp) (max +firm_least firm)))
		;where it is on the course, and how far off its way it looks, by its mind
		(setq far (mind-keep mind +keep_far))
		(defq at (. world :place 0) axes (quat-axes (. world :turn 0)) long (course-long course) astray (mind-keep mind +keep_astray))
		(setq look (+ look (* (- (max (neg +look_most) (min +look_most astray)) look) (min +double_1 (* dt +look_rate))))
			nod (+ nod (* (- (if (or (> down +double_0) (= told +told_limp)) +nod_down (* +nod_most (sin (* clock +nod_rate)))) nod) (min +double_1 (* dt +look_rate)))))
		(. world :step dt)
		(droid-roll (get :rig this) world robot dt)
		;fallen, or no further on
		(defq fallen (or (< (second (second axes)) +upright_least) (< (second at) (- (second (course-at course far)) +fallen_deep)))
			down (if (and fallen (/= told +told_limp)) (+ down dt) +double_0)
			stuck (if (or (/= told +told_walk) (> far (+ best +double_1/4))) +double_0 (+ stuck dt)) best (if (= stuck +double_0) far best) to :nil
			;where the square it is on starts
			square (* +piece_long (n2d (n2i (/ far +piece_long)))))
		(cond
			((and (> down +fallen_most) (< (++ tries) +tries_most)) (++ falls) (setq to square))
			;over the line, and round again, but not one that burns
			((and (= wreck +double_0) (>= (+ far +double_1) long)) (setq to long ends :t))
			((or (> down +fallen_most) (> stuck +stuck_most))
				(if (> down +fallen_most) (++ falls))
				(++ helped)
				(setq to (+ square +piece_long) tries 0)))
		(if to (setq to (+ to +double_1/4)))
		;over the line, or helped over it, that is once round
		(when (and to (>= to (- long +double_1)))
			(setq lap_last lap_time lap_best (if (= laps 0) lap_time (min lap_best lap_time)) lap_time +double_0)
			(++ laps))
		;back to the start, whole again, as it blew up or came to the end
		(when ends
			(setq to +double_1)
			(. this :mend))
		(lower :laps :lap_time :lap_last :lap_best :far :best :clock :firm :down :stuck :falls :tries :helped)
		(if to (. this :put (if (< to (- long +double_1)) to +double_1) :nil mates))
		this)
)

(defclass Squad (course members) :nil
	; (Squad course members) -> squad
	;one of each of those, a list, each a (kind [weapons]), at the start of a course,
	;the first of them at the front; the other tasks of the node have a turn between
	;them, (task-slice)
	(def this :runners (map (lambda ((kind &optional weapons)) (task-slice) (Runner course kind weapons)) members))
	(. this :grid (map! (const !) '() 0 (length members)))

	(defmethod :grid (order)
		; (. squad :grid order) -> squad
		;all of them at the start, fresh, (. runner :fresh), three abreast, in an
		;order by their numbers, the first of it at the front
		(defq runners (get :runners this))
		(each (# (defq back (- (length order) (!) 1))
				(. (. (elem-get runners %0) :fresh) :put (+ +double_1 (/ (* +squad_apart (n2d back)) (const (n2d +squad_abreast)))) (* +squad_side (n2d (- (% back +squad_abreast) (/ +squad_abreast 2))))))
			order)
		this)

	(defmethod :tell (told)
		; (. squad :tell told) -> squad
		(each (# (. %0 :tell told)) (get :runners this))
		this)

	(defmethod :under (eye way slack)
		; (. squad :under eye way slack) -> :nil | num
		;which of them a line from an eye goes to, (view-nearest)
		(view-nearest (map (# (. %0 :place)) (get :runners this)) eye way +robot_big slack))

	(defmethod :step (dt)
		; (. squad :step dt) -> squad
		;each met by the nearest of its mates, then all of them on by dt
		(defq runners (get :runners this) there (filter (# (not (. %0 :gone?))) runners))
		(if (nempty? there) (squad-meet (map (# (get :mind %0)) there) (map (# (get :world %0)) there)))
		(each (lambda (runner) (. runner :step dt (map (# (. %0 :place)) (filter (# (nql %0 runner)) there)))) runners)
		this)
)

;module
(export-symbols '())
(export-classes '(Runner Squad))
(env-pop)
