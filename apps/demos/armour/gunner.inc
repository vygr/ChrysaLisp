;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the autopilot's gunner
;
; A hand on the pointer, and a finger on each trigger: it moves the sight
; over the view no quicker than a hand would, the body turns to that as it
; does to a pointer, and it fires by the same charges, so whoever only
; watches sees the game played. A machine in sight comes first, the
; nearest, bolts in bursts at any and missiles at the big; with none about
; for a while it brings down a building.
;
;	(defq gunner (Gunner))
;	(bind '(bolt missile) (. gunner :step dt seconds units eye way right up
;		wide tall seen building bolts missiles))
;	(. gunner :stick)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "./units.inc")

;module
(env-push)

(defq
	;how often it looks about, how far off it takes on a machine, how long
	;it stays with one it has lost sight of
	+gunner_look +double_1/4 +gunner_far (n2d 220) +gunner_keep +double_2
	;how quick the hand is, of what is left to go a second, and at most, the
	;view 2 across, and how near the view's edge it goes
	+hand_quick +double_6 +hand_most +double_3 +hand_edge (n2d 0.95)
	;how fast a bolt goes, to aim ahead of what moves, how high on a machine
	;it aims, of its eye's height, and how near a bolt is near enough, of
	;its width
	+gunner_bolt (n2d 400) +gunner_high (n2d 0.65) +gunner_near +double_1
	;a gun spent rests till its charge is this; how long at least between
	;missiles
	+gunner_rest (n2d 0.55) +missile_every (n2d 0.7)
	;with no machine in sight so long, a building, once a gun has the
	;charge for it: from how near to how far, how long at most at one, and
	;how long after till the next
	+idle_for (n2d 1.5) +building_near (n2d 40) +building_far (n2d 200) +building_for +double_6 +building_again +double_3)

(defclass Gunner () :nil
	; (Gunner) -> gunner
	(def this :across +double_0 :high +double_0 :unit :nil :seen +double_-10 :looked +double_-10 :busy +double_0
		:place :nil :place_at +double_0 :shots 0 :bolts_rest :nil :missiles_rest :nil :missile_at +double_-10)

	(defmethod :stick ()
		; (. gunner :stick) -> (across up)
		;where it has the sight, as a pointer's, -1 to 1 each way
		(list (get :across this) (get :high this)))

	(defmethod :on? ()
		; (. gunner :on?) -> :t | :nil
		;has it anything to shoot at
		(if (or (get :unit this) (get :place this)) :t))

	(defmethod :choose (seconds units eye way seen)
		; (. gunner :choose seconds units eye way seen) -> gunner
		;the machine to shoot at: the one it has, while it is in sight or was
		;not long ago, else the nearest in sight, one behind as if further
		(defq mine (get :unit this) in_sight (lambda (u) (seen eye (. u :eye))))
		(cond
			((and mine (> (get :life mine) +double_0) (find mine (get :all units)) (in_sight mine)) (def this :seen seconds))
			((and mine (> (get :life mine) +double_0) (find mine (get :all units)) (< (- seconds (get :seen this)) +gunner_keep)))
			(:t (defq near (reduce (lambda (out u)
						(defq to (nums-sub (. u :eye) eye) far (vec-length to))
						(and (> (get :life u) +double_0) (< far +gunner_far)
							(push out (list (* far (- (const (n2d 1.5)) (* +double_1/2 (/ (nums-dot to way) (max +double_1 far))))) u)))
						out)
					(get :all units) (list)))
				(sort near (# (if (< (first %0) (first %1)) -1 1)))
				(setq mine (some (# (and (in_sight (second %0)) (second %0))) near))
				(def this :unit mine)
				(if mine (def this :seen seconds))))
		this)

	(defmethod :aimed (unit eye)
		; (. gunner :aimed unit eye) -> doubles
		;the place on a machine to aim at, ahead of it as it goes by as long as
		;a bolt takes, a missile too, so the sight never jumps between them
		(defq at (. unit :eye) y (get :y unit) yaw (get :yaw unit) on (/ (* (get :speed unit) (vec-dist at eye)) +gunner_bolt))
		(doubles (+ (first at) (* (sin yaw) on)) (+ y (* (- (second at) y) +gunner_high)) (- (third at) (* (cos yaw) on))))

	(defmethod :step (dt seconds units eye way right up wide tall seen building bolts missiles)
		; (. gunner :step dt seconds units eye way right up wide tall seen building bolts missiles) -> (bolt missile)
		;on by dt: the sight moved, and whether to fire a bolt, and a missile,
		;now; eye way right and up the view's, wide and tall half its size at 1
		;from the eye; (seen from to) is nothing between two places, (building)
		;a place on one to bring down, or :nil; and the charges of its guns
		(raise :across :bolts_rest :missiles_rest)
		(when (> (- seconds (get :looked this)) +gunner_look)
			(def this :looked seconds)
			(. this :choose seconds units eye way seen))
		(defq unit (get :unit this) place (get :place this)
			;each gun spent is left till it has some to fire again
			bolts_rest (if bolts_rest (< (get :level bolts) +gunner_rest) (< (get :level bolts) (get :cost bolts)))
			missiles_rest (if missiles_rest (< (get :level missiles) +gunner_rest) (< (get :level missiles) (get :cost missiles)))
			missile (and (not missiles_rest) (> (- seconds (get :missile_at this)) +missile_every)
				(or place (and unit (or bolts_rest (/= (get :design unit) 0))))))
		(if unit (def this :busy seconds :place (setq place :nil)))
		;a building, once it has been quiet, the missiles for it there
		(cond
			(place
				(when (or (<= (get :shots this) 0) (> (- seconds (get :place_at this)) +building_for))
					(def this :place (setq place :nil) :busy (+ seconds (const (- +building_again +idle_for))))))
			((and (not unit) (> (- seconds (get :busy this)) +idle_for) (or (and (not missiles_rest) (> (get :level missiles) +gunner_rest)) (> (get :level bolts) (const (n2d 0.95)))))
				(if (setq place (building)) (def this :place place :place_at seconds :shots 3)
					;none that way, and not asked again at once
					(def this :busy (- seconds (const (- +idle_for +double_1)))))))
		(defq at (cond (unit (. this :aimed unit eye)) (place)) to_x +double_0 to_y +double_0 on :nil)
		(when at
			(defq to (nums-sub at eye) ahead (nums-dot to way) x (nums-dot to right) y (nums-dot to up))
			(cond
				((> ahead +double_1)
					(setq to_x (/ x (* ahead wide)) to_y (/ y (* ahead tall))
						on (and (< (abs to_x) +hand_edge) (< (abs to_y) +hand_edge))))
				;behind: the sight to that side, and the body round after it
				((setq to_x (if (< x +double_0) +double_-1 +double_1))))
			(setq to_x (max (neg +hand_edge) (min +hand_edge to_x)) to_y (max (neg +hand_edge) (min +hand_edge to_y))))
		;the hand, the slower the nearer it is
		(defq k (min +double_1 (* +hand_quick dt)) most (* +hand_most dt)
			across (+ across (max (neg most) (min most (* k (- to_x across)))))
			high_at (+ (get :high this) (max (neg most) (min most (* k (- to_y (get :high this)))))))
		;is the sight on it, near enough, and it in sight
		(if on (setq on (and (or place (= (get :seen this) (get :looked this)))
			(< (max (* (abs (- to_x across)) ahead wide) (* (abs (- to_y high_at)) ahead tall))
				(if unit (* +gunner_near (elem-get *unit_wide* (get :design unit))) +double_3)))))
		(setq missile (and on missile))
		(when missile
			(def this :missile_at seconds :shots (dec (get :shots this))))
		(def this :across across :high high_at :bolts_rest bolts_rest :missiles_rest missiles_rest)
		(list (and on (not bolts_rest)) missile))
	)

;module
(export-symbols '(+building_near +building_far))
(export-classes '(Gunner))
(env-pop)
