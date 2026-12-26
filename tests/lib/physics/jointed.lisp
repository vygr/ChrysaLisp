(report-header "Jointed, parts held together by hinges with motors, lib/physics/jointed.inc")

(import "lib/physics/jointed.inc")

(defq +jt_least (const (n2d 0.001)) +jt_fold (const (n2d 1.2)) jt_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z))) jt_dt (const (/ +double_1 (n2d 60)))
	jt_ground (list (list (jt_at 0 -1 0) (jt_at 50 1 50) :nil)) jt_near (lambda (a b far) (< (abs (- a (n2d b))) (n2d far))))
(defun jt-run (world secs) (times (* secs 60) (. world :step jt_dt)))

;a box let go of
(defq jt_world (Jointed) jt_box (. jt_world :part (jt_at 0 10 0) (jt_at 0.2 0.2 0.2) +double_5))
(jt-run jt_world 1)
(assert-true "it falls as all things do" (jt_near (second (. jt_world :place jt_box)) 5.095 0.02))
(. (. jt_world :solids jt_ground) :step jt_dt)
(jt-run jt_world 3)
(assert-true "and lies on the ground" (jt_near (second (. jt_world :place jt_box)) 0.2 0.005))
(assert-true "still" (and (< (vec-length (. jt_world :vel jt_box)) (const (n2d 0.01))) (< (vec-length (. jt_world :spin jt_box)) (const (n2d 0.02)))))

;on a slope it grips one, and slides on a steep one
(defun jt-slope (angle)
	(defq turn (quat-axis-angle (jt_at 1 0 0) (n2d angle)) world (Jointed) up (quat-vec3-rot turn (jt_at 0 1.21 0)))
	(. world :solids (list (list (jt_at 0 0 0) (jt_at 20 1 20) turn)))
	(defq box (. world :part up (jt_at 0.3 0.2 0.3) +double_5 turn))
	(jt-run world 2)
	(vec-dist up (. world :place box)))
(assert-true "it stays on a slope" (< (jt-slope 0.4) +double_1/20))
(assert-true "and slides down a steep one" (> (jt-slope 0.95) +double_1/2))

;a pendulum swings through and keeps to its hinge
(defq jt_world (Jointed) jt_post (. jt_world :part (jt_at 0 5 0) (jt_at 0.1 0.1 0.1) +double_0)
	jt_bob (. jt_world :part (jt_at 0 5 1) (jt_at 0.1 0.1 0.1) +double_1)
	jt_pin (. jt_world :hinge jt_post jt_bob (jt_at 0 5 0) (jt_at 1 0 0)) jt_most +double_0 jt_least +double_0 jt_open +double_0)
(times 240 (. jt_world :step jt_dt)
	(setq jt_open (max jt_open (. jt_world :open jt_pin)) jt_most (max jt_most (. jt_world :angle jt_pin)) jt_least (min jt_least (. jt_world :angle jt_pin))))
(assert-true "a post of no mass said does not move" (every (const =) (. jt_world :place jt_post) (jt_at 0 5 0)))
(assert-true "a hinge comes open no more than a hair, a light thing at the end of a long arm" (< jt_open (const (n2d 0.005))))
(assert-true "and is swung on in its plane" (< (abs (first (. jt_world :place jt_bob))) (const (n2d 0.0001))))
(assert-true "it goes up as far on the other side, and comes back" (and (> jt_most (- +double_pi +double_1/20)) (< jt_least +double_1/20)))

;a leg of two parts under a weight: a motor at the knee, bent, and it gone limp
(defun jt-leg (aim)
	(defq world (. (Jointed) :solids jt_ground) low (. world :part (jt_at 0 0.15 0) (jt_at 0.3 0.15 0.3) +double_2)
		high (. world :part (jt_at 0 0.6 0) (jt_at 0.1 0.3 0.1) +double_5) knee (. world :hinge low high (jt_at 0 0.3 0) (jt_at 1 0 0) (neg +jt_fold) +jt_fold))
	(. world :kick high (jt_at 0 0 1))
	(if aim (. world :drive knee (n2d aim) (const (n2d 200))))
	(jt-run world 3)
	(list (. world :angle knee) (. world :open knee)))
(bind '(jt_held jt_gap) (jt-leg 0.3))
(assert-true "a motor holds a weight up near the angle it is told" (jt_near jt_held 0.3 0.05))
(assert-true "the joint shut" (< jt_gap +jt_least))
(bind '(jt_limp jt_gap) (jt-leg :nil))
(assert-true "limp, it folds as far as it goes and no further" (<= (const (n2d 1.1)) (abs jt_limp) (const (n2d 1.21))))
(assert-true "shut too" (< jt_gap +jt_least))

;a ball joint: a weight that hangs by one swings any way, no further than it
;leans; and a foot under a leg lies flat on a slope of either way, the leg
;stood up on it by a motor told to lean as much
(defun jt-hung (push lean)
	; (jt-hung push lean) -> (most open across)
	;the most a weight hung from a post leans, pushed, how far the joint
	;opened and how far off the way of the push it went
	(defq world (Jointed) post (. world :part (jt_at 0 5 0) (jt_at 0.1 0.1 0.1) +double_0) bob (. world :part (jt_at 0 4 0) (jt_at 0.1 0.1 0.1) +double_1)
		ball (. world :ball post bob (jt_at 0 5 0) (jt_at 0 1 0) (jt_at 1 0 0) lean) most +double_0 open +double_0 off +double_0 side (vec-norm (nums-cross push (jt_at 0 1 0))))
	(. world :kick bob push)
	(times 120 (. world :step jt_dt)
		(setq most (max most (. world :angle ball)) open (max open (. world :open ball)) off (max off (abs (nums-dot side (. world :place bob))))))
	(list most open off))
(assert-list-eq "hung by a ball joint a weight swings the way it is pushed, whichever that is" '((:t :t :t) (:t :t :t) (:t :t :t)) (map (lambda ((x z))
		(bind '(most open off) (jt-hung (jt_at x 0 z) :nil))
		(list (< +double_1/2 most +double_1) (< open (const (n2d 0.005))) (< off (const (n2d 0.01)))))
	'((2.0 0.0) (0.0 2.0) (-1.5 1.5))))
(assert-true "and no further than it leans, but for the hair a hinge gives too" (jt_near (first (jt-hung (jt_at 3 0 1) (const (n2d 0.4)))) 0.4 0.04))
(defun jt-foot (axis angle)
	; (jt-foot axis angle) -> (flat upright)
	;how near a foot lies to a slope, 1 flat, and how near upright its leg is
	(defq turn (quat-axis-angle axis (n2d angle)) world (. (Jointed) :solids (list (list (quat-vec3-rot turn (jt_at 0 -1 0)) (jt_at 20 1 20) turn)))
		foot (. world :part (jt_at 0 0.1 0) (jt_at 0.2 0.04 0.2) +double_1) leg (. world :part (jt_at 0 0.4 0) (jt_at 0.05 0.25 0.05) +double_2)
		ball (. world :ball leg foot (jt_at 0 0.15 0) (jt_at 0 1 0) (jt_at 1 0 0) +double_1))
	(. world :drive ball (doubles (* (first axis) (n2d angle)) (* (third axis) (n2d angle))) (const (n2d 60)) (const (n2d 900)) +double_4)
	(jt-run world 2)
	(list (nums-dot (second (quat-axes (. world :turn foot))) (quat-vec3-rot turn (jt_at 0 1 0))) (second (second (quat-axes (. world :turn leg))))))
(assert-list-eq "a foot on a ball joint lies flat on a slope, whichever way that is, and its motor keeps the leg up" '(:t :t :t) (map (lambda (axis)
		(every (# (> %0 (const (n2d 0.995)))) (jt-foot axis 0.3))) (list (jt_at 1 0 0) (jt_at 0 0 1) (vec-norm (jt_at 1 0 1)))))

;what is straight under a place: a floor, a box on it, a slope
(defq jt_tip (quat-axis-angle (jt_at 1 0 0) (const (n2d 0.4))) jt_steps (. (Jointed) :solids (list (list (jt_at 0 -1 0) (jt_at 9 1 9) :nil)
		(list (jt_at 2 0.25 0) (jt_at 0.5 0.25 0.5) :nil) (list (jt_at -4 0 0) (jt_at 1 0.5 2) jt_tip))))
(defun jt-under? (at far way)
	; (jt-under? at far way) -> :t | :nil
	(defq under (. jt_steps :under at +double_3))
	(and under (jt_near (first under) far 0.0001) (< (vec-dist (second under) way) (const (n2d 0.0001)))))
(assert-true "a floor is as far under a place as it is high" (jt-under? (jt_at 0 1.5 0) 1.5 (jt_at 0 1 0)))
(assert-true "a box on it is nearer" (jt-under? (jt_at 2.4 1.5 0) 1.0 (jt_at 0 1 0)))
(assert-true "a slope's way out is as it leans" (jt-under? (jt_at -4 2 0) (- 2.0 (/ 0.5 (cos 0.4))) (quat-vec3-rot jt_tip (jt_at 0 1 0))))
(assert-true "just in the floor is none, and up out of it" (jt-under? (jt_at 0 -0.01 0) 0.0 (jt_at 0 1 0)))
(assert-list-eq "none over the edge, nor further than was asked" '(:nil :nil) (list (. jt_steps :under (jt_at 20 1 0) +double_3) (. jt_steps :under (jt_at 0 4 0) +double_3)))
