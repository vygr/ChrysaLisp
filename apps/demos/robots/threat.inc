;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The threat controller of a battle: whom each robot is to shoot at, and with what.
; Where it goes is another's, (. battle :orders), and neither waits on the other.
;
; It has an overview first, all there is on the ground as it is now, a +seen each:
; the robots of both sides and the drones, where they are, how much they can take
; yet, what charge they have, whom they are on, and how near the cores they are. By
; that, and what one robot knows of itself, each of those it is against is given
; its +rival, numbers 0 to 1, among them what only the whole of it shows: how many
; more of them than of us are by our core, how many go with it, how many of ours are
; on it already. A weight for each of those, added up, is how big a threat it is,
; for its bolts and for its missiles. The biggest its gun can turn to and see is
; what a gun is on, and it holds its fire if none is over 0, ./arms.inc.
;
; The weights are a rule, +threat_weights, written by hand, or it is learnt,
; ./threat_net.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./battle.inc")

;one of all there are, the robots by their numbers and then the drones: where it is,
;:nil if it is not to be shot at, how it goes, its +side, what it can take yet, the charge of its
;bolts and of its missiles, 0 if it can fire none, and the numbers of those its guns are on
(enums +seen 0
	(enum at vel side armour bolts missiles on))
;what one robot makes of one it is against, 0 to 1 each. Of that one: 1 always; how
;near it is; is there nothing in the way to it; how soon it would be done for; the charge of its bolts, and of its
;missiles; how fast it goes; has it our core; how near our core it is, and theirs;
;the first of those, by how many more of them than of us are there; how many go with
;it; is it on me; is it a drone; how many of ours are on it; am I; and how near the
;one of ours that has their core it is. Of both: how near our core it is, if I am to
;defend that; how near theirs, if I am to attack it; and how near me, if I have it. And of me, the same for all of
;them: how hurt I am, the charge of my bolts, and of my missiles, have I their core,
;and what I am to do, a 1 for my +duty. And last, of each, is it no further off than my
;bolts go, and than my missiles
(enums +rival 0
	(enum one near clear weak bolts missiles fast carrier by_core by_theirs rush crowd on_me drone taken mine by_carrier guards opens chased hurt my_bolts my_missiles carrying)
	(group duty (enum attack escort defend))
	(enum bolts_on missiles_on))

;module
(env-push)

;how often each looks again, seconds
(defq +judge_every (n2d 0.4)
	;how far off one is no nearer than any, further than a bolt goes, how far from a core is by it, and from one
	;of them is with it, metres
	+near_far (n2d 70) +core_watch (n2d 22) +crowd_by (n2d 9)
	;of how many more, or how many, is all there is to say
	+many_all +double_3
	;what the one that can take most can in a battle, a bruiser
	+armour_all (n2d 108)
	;and how fast is as fast as any, metres a second
	+fast_all +double_8
	;how high over the middle of one it is seen from, and seen by
	+sight_up (doubles +double_0 (n2d 0.3) +double_0))
;module

;a weight, for bolts and for missiles, of each +rival it goes by: how big a threat it is
(defq +threat_weights `'(
		(,+rival_one 0.1 -0.8) (,+rival_near 1.6 1.2) (,+rival_clear 0.8 0.8) (,+rival_weak 0.6 0.2) (,+rival_bolts 0.2 0.2) (,+rival_missiles 0.3 0.4) (,+rival_fast -0.1 0.2)
		(,+rival_carrier 2.0 2.0) (,+rival_by_core 0.3 0.3) (,+rival_rush 0.8 0.8) (,+rival_crowd 0.1 0.3) (,+rival_on_me 0.3 0.2) (,+rival_drone -0.8 -1.2)
		(,+rival_taken 0.3 0.3) (,+rival_mine 0.2 0.2) (,+rival_by_carrier 0.6 0.6) (,+rival_guards 1.0 1.0) (,+rival_opens 0.6 0.6) (,+rival_chased 0.6 0.6)
		(,+rival_my_bolts 0.2 0.0) (,+rival_my_missiles 0.0 0.4)))

(defun threat-rule (weights)
	; (threat-rule weights) -> (doubles doubles)
	;a weight for each +rival, for bolts and for missiles, 0 of one that is not in the list
	(defq out (map (const (lambda (&ignore) (fill (cap +rival_size (doubles)) +rival_size +double_0))) '(0 1)))
	(each (lambda ((which bolts missiles)) (each (# (elem-set %0 which (n2d %1))) out (list bolts missiles))) weights)
	out)

(defun threat-ruled (weights)
	; (threat-ruled weights) -> decide
	;what (Threats) decides by, of the weights of a rule, (threat-rule)
	(list (lambda (weights which senses)
		(map (lambda (weigh) (map (# (if %0 (nums-dot weigh %0) +double_0)) senses)) weights)) weights))

(defun gunners-charge (gunners homes)
	; (gunners-charge gunners homes) -> double
	;the most any has of those that shoot what homes, or of those that do not: 0 if
	;none can fire, there is none, or it is spent and waits to be charged again
	(reduce (lambda (most gunner) (if (and (not (get :spent gunner)) (eql (gun-homes? (get :weapon gunner)) homes)) (max most (min +double_1 (get :level (get :charge gunner)))) most)) gunners +double_0))

(defun gunners-reach (gunners homes)
	; (gunners-reach gunners homes) -> double
	;how far the furthest goes of those that shoot what homes, or of those that do not, 0 of none
	(reduce (lambda (most gunner) (if (eql (gun-homes? (get :weapon gunner)) homes) (max most (elem-get (elem-get +weapons (get :weapon gunner)) +gun_far)) most)) gunners +double_0))

(defun part-of (n all)
	; (part-of n all) -> double
	;0 to 1, of a double
	(max +double_0 (min +double_1 (/ n all))))

(defclass Threats (battle drones &optional decide) :nil
	; (Threats battle drones [decide]) -> threats
	;decide is a (judges by), and (judges by which senses) -> (worths worths) is how big
	;a threat each is by what is sensed of it, :nil one not there, for bolts and for
	;missiles: the rule of +threat_weights if not said
	(def this :battle battle :drones drones :decide (ifn decide (threat-ruled (threat-rule +threat_weights))) :seen (list) :many_fliers (length (get :fliers drones))
		;what each robot makes of those it is against, (:worths), and how long till it looks again, no two of them at once
		:worths (map (const (lambda (&ignore) :nil)) (get :runners battle))
		:left (map (lambda (&ignore) (* +judge_every (/ (n2d (!)) (n2d (length (get :runners battle)))))) (get :runners battle)))

	(defmethod :see (foes)
		; (. threats :see foes) -> (seen ...)
		;all there is as it is now; foes are the numbers of the robots each +side is
		;against, that a gun has its marks by, the drones after them
		(raise :battle :drones)
		(defq runners (get :runners battle) many (length runners)
			on-whom (lambda (gunners side)
				(defq against (elem-get foes side) few (length against))
				(map (lambda (gunner) (defq mark (get :mark gunner)) (if (< mark few) (elem-get against mark) (+ many (- mark few))))
					(filter (# (get :mark %0)) gunners))))
		(cat (map (lambda (runner)
				(defq gunners (get :gunners runner))
				(list (if (= (get :wreck runner) +double_0) (. runner :place)) (. (get :world runner) :vel 0) (get :side runner) (get :armour runner)
					(gunners-charge gunners :nil) (gunners-charge gunners :t) (on-whom gunners (get :side runner)))) runners)
			(map (lambda (flier target)
				(defq gunners (list (elem-get flier +flier_gunner)))
				(list (if target (first target)) (elem-get flier +flier_vel) (get :side drones) (elem-get flier +flier_armour) (gunners-charge gunners :nil) +double_0 (on-whom gunners (get :side drones))))
				(get :fliers drones) (. drones :targets))))

	(defmethod :senses (which against)
		; (. threats :senses which against) -> ((rival ...) ...)
		;what one of the robots makes of each of those numbers, in what was last seen, a
		;doubles of a +rival each, or :nil of one not to be shot at
		(raise :battle :drones :seen)
		(defq ground (get :world drones) runners (get :runners battle) many (length runners) runner (elem-get runners which) me (elem-get seen which) side (elem-get me +seen_side) other (other-side side) here (elem-get me +seen_at) eye (nums-add here +sight_up)
			cores (get :cores battle) core (. battle :core_at side) their_core (. battle :core_at other) thief (second (elem-get cores side)) carrier (second (elem-get cores other)) carrying (eql carrier which)
			of-side (lambda (whose) (filter (# (and (elem-get %0 +seen_at) (= (elem-get %0 +seen_side) whose))) seen)) mates (of-side side) others (of-side other)
			by (lambda (at to all) (- +double_1 (part-of (ground-dist at to) all))) yes (# (if %0 +double_1 +double_0)) part (# (part-of (n2d %0) +many_all))
			by-core (lambda (them) (length (filter (# (< (ground-dist (elem-get %0 +seen_at) core) +core_watch)) them)))
			bolts_far (gunners-reach (get :gunners runner) :nil) missiles_far (gunners-reach (get :gunners runner) :t)
			more (part (- (by-core others) (by-core mates))) theirs (map (# (elem-get %0 +seen_at)) others)
			mine_on (elem-get me +seen_on) job (get :job runner) defends (yes (= job +duty_defend)) attacks (yes (= job +duty_attack))
			of_me (cat (doubles (. runner :hurt) (elem-get me +seen_bolts) (elem-get me +seen_missiles) (yes carrying)) (apply (const doubles) (map! (# (yes (= job (!)))) '() 0 +duty_size))))
		(map (lambda (num)
				(defq them (elem-get seen num))
				(enum-bind +seen them at vel side armour bolts missiles on)
				(when at
					(defq near (by here at +near_far) by_core (by at core +core_watch) by_theirs (by at their_core +core_watch))
					(nums-convert (cat (doubles +double_1 near (yes (not (. ground :cast eye (nums-scale (defq way (nums-sub (nums-add at +sight_up) eye)) (recip (defq far (max +double_1/4 (vec-length way))))) far))) (- +double_1 (part-of armour +armour_all)) bolts missiles (part-of (vec-length vel) +fast_all)
						(yes (eql thief num)) by_core by_theirs (* by_core more)
						(if (< num many) (part (dec (length (filter (# (< (ground-dist %0 at) +crowd_by)) theirs)))) +double_0)
						(yes (find which on)) (yes (>= num many)) (part (length (filter (# (find num (elem-get %0 +seen_on))) mates))) (yes (find num mine_on))
						(if (and carrier (not carrying)) by_theirs +double_0)
						(* defends by_core) (* attacks by_theirs) (if carrying near +double_0)) of_me (doubles (yes (< far bolts_far)) (yes (< far missiles_far)))) (doubles))))
			against))

	(defmethod :judge (which against)
		; (. threats :judge which against) -> (worths worths)
		;how big a threat each of those is to one of the robots, for its bolts and for its
		;missiles, one not to be shot at none
		(bind '(judges by) (get :decide this))
		(judges by which (. this :senses which against)))

	(defmethod :step (dt side foes)
		; (. threats :step dt side foes) -> threats
		;on by dt: those of a side whose turn it is look again
		(raise :battle :drones :left :worths :many_fliers)
		(defq runners (get :runners battle) many (length runners) due (list))
		(each (lambda (runner long)
				(when (= (get :side runner) side)
					(setq long (- long dt))
					(when (<= long +double_0)
						(setq long (+ long +judge_every))
						(if (= (get :wreck runner) +double_0) (push due (!))))
					(elem-set left (!) long))) runners left)
		;fewer drones, and the numbers of those left are others: all look again
		(when (/= many_fliers (defq now (length (get :fliers drones))))
			(def this :many_fliers now)
			(setq due (filter (# (= (get :wreck (elem-get runners %0)) +double_0)) (. battle :side side))))
		(when (nempty? due)
			(def this :seen (. this :see foes))
			(defq against (cat (elem-get foes side) (if (= (get :side drones) side) '() (map! (# (+ many (!))) '() 0 (length (get :fliers drones))))))
			(each (# (elem-set worths %0 (. this :judge %0 against))) due))
		this)

	(defmethod :worths (which)
		; (. threats :worths which) -> :nil | (worths worths)
		;what one of the robots last made of those it is against, (:judge)
		(elem-get (get :worths this) which))
)

;module
(export-symbols '(+threat_weights threat-rule threat-ruled gunners-charge part-of))
(export-classes '(Threats))
(env-pop)
