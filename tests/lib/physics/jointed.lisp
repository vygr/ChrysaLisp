(report-header "Jointed, parts held together by hinges with motors, lib/physics/jointed.inc")

(import "lib/physics/jointed.inc")
(import "lib/asm/boot_image.inc")

(defq +jt_least (const (n2d 0.001)) +jt_fold (const (n2d 1.2)) jt_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z))) jt_dt (const (/ +double_1 (n2d 60)))
	jt_ground (list (list (jt_at 0 -1 0) (jt_at 50 1 50) :nil)) jt_near (lambda (a b far) (< (abs (- a (n2d b))) (n2d far))))
(defun jt-run (world secs) (times (* secs 60) (. world :step jt_dt)))

;a box let go of
;how near is near, and how far is well away
(defq jt_hair (const (n2d 0.02)) jt_apart (const (n2d 0.4)))
(defq jt_world (Jointed) jt_box (. jt_world :part (jt_at 0 10 0) (jt_at 0.2 0.2 0.2) +double_5))
(jt-run jt_world 1)
(assert-true "it falls as all things do" (jt_near (second (. jt_world :place jt_box)) 5.095 0.02))
(. (. jt_world :solids jt_ground) :step jt_dt)
(jt-run jt_world 3)
(assert-true "and lies on the ground" (jt_near (second (. jt_world :place jt_box)) 0.2 0.005))
(assert-true "still" (and (< (vec-length (. jt_world :vel jt_box)) (const (n2d 0.01))) (< (vec-length (. jt_world :spin jt_box)) jt_hair)))

;one that is in the ground already, as a foot in a jam is, is eased out of it and
;not thrown: how fast it goes at most, and where it is then
(defun jt-buried (deep)
	(defq world (. (Jointed) :solids jt_ground) box (. world :part (jt_at 0 (- +double_1/5 deep) 0) (jt_at 0.2 0.2 0.2) +double_5) top +double_0)
	(times 60 (. world :step jt_dt) (setq top (max top (vec-length (. world :vel box)))))
	(list top (second (. world :place box))))
(each (lambda (deep)
	(bind '(top high) (jt-buried deep))
	(assert-true "what is in the ground is not thrown out of it" (< top (const (n2d 2.5))))
	(assert-true "and is out of it soon" (jt_near high 0.2 0.05))) (map (const n2d) '(0.02 0.1 0.2)))

;more loose parts than can all be tried with each other is said, not let through
(defun jt-loose (many)
	(defq world (Jointed))
	(times many (. world :part (jt_at (!) 0 0) (jt_at 0.2 0.2 0.2) +double_5))
	(length (. world :design)))
(assert-true "as many loose parts as may meet" (> (jt-loose 45) 0))
(assert-error "and more is an error" (jt-loose 47) "too many pairs of parts")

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
(assert-true "limp, it folds as far as it goes and no further" (<= +double_1 (abs jt_limp) (const (n2d 1.21))))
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
(assert-true "and no further than it leans, but for the hair a hinge gives too" (jt_near (first (jt-hung (jt_at 3 0 1) jt_apart)) 0.4 0.04))
;told how far it may twist it goes no further round, however it is spun, and else
;round and round
(defun jt-twist (twist)
	; (jt-twist twist) -> radians
	;the most a weight that hangs is seen turned about the way it hangs, spun hard
	(defq world (Jointed) post (. world :part (jt_at 0 5 0) (jt_at 0.1 0.1 0.1) +double_0) bob (. world :part (jt_at 0 4 0) (jt_at 0.1 0.1 0.1) +double_1) most +double_0)
	(. world :ball post bob (jt_at 0 5 0) (jt_at 0 1 0) (jt_at 1 0 0) :nil twist)
	(. world :send bob (jt_at 0 4 0) (quat-unity) (jt_at 0 0 0) (jt_at 0 6 0))
	(times 60 (. world :step jt_dt)
		(bind '(x & z) (first (quat-axes (. world :turn bob))))
		(setq most (max most (abs (atan2 z x)))))
	most)
(assert-true "a ball joint twists no further than it is told" (jt_near (jt-twist jt_apart) jt_apart 0.04))
(assert-true "and all the way round if it is not" (> (jt-twist :nil) +double_3))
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
(defq jt_tip (quat-axis-angle (jt_at 1 0 0) jt_apart) jt_steps (. (Jointed) :solids (list (list (jt_at 0 -1 0) (jt_at 9 1 9) :nil)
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

;what is met: a face, an edge or a corner of either, and what is stood on is
;stood on, still
(defun jt-rest (solids half mass at &optional turn secs)
	; (jt-rest solids half mass at [turn secs]) -> (world box from)
	;a box let go of over solids, for so long, and where it was a second in
	(defq world (. (Jointed) :solids solids) box (. world :part at half mass turn))
	(jt-run world 1)
	(defq from (. world :place box))
	(jt-run world (ifn secs 2))
	(list world box from))
(defun jt-crept (rest) (bind '(world box from) rest) (vec-dist from (. world :place box)))
(assert-true "a box on a floor does not creep, not a hair" (< (jt-crept (jt-rest jt_ground (jt_at 0.05 0.1 0.05) +double_4 (jt_at 0 0.11 0))) (const (n2d 0.0002))))
(defq jt_lean (quat-axis-angle (jt_at 1 0 0) (const (n2d 0.3))) jt_up (quat-vec3-rot jt_lean (jt_at 0 1 0)) jt_hill (list (list (nums-scale jt_up +double_-1) (jt_at 20 1 20) jt_lean)))
(assert-true "nor on a slope" (< (jt-crept (jt-rest jt_hill (jt_at 0.1 0.1 0.1) +double_4 (nums-scale jt_up (const (n2d 0.101))) jt_lean)) (const (n2d 0.0005))))
(bind '(jt_world jt_plate &ignore) (jt-rest (list (list (jt_at 0 0.5 0) (jt_at 0.02 0.5 5) :nil)) (jt_at 0.5 0.05 0.5) +double_4 (jt_at 0 1.06 0)))
(assert-true "a plate lies on a thin wall no corner of it is near" (jt_near (second (. jt_world :place jt_plate)) 1.05 0.003))
(assert-true "and is pressed as hard as it weighs" (jt_near (. jt_world :press jt_plate) 39.2 2))
(defq jt_edge (quat-axis-angle (jt_at 0 0 1) (const (/ +double_pi +double_4))))
(defq jt_ridge (quat-axis-angle (jt_at 1 0 0) (const (/ +double_pi +double_4))) jt_ridges (map (# (list (jt_at 0 0 %0) (jt_at 1 0.1 0.1) jt_ridge)) '(-0.6 0.6)))
(bind '(jt_world jt_bar &ignore) (jt-rest jt_ridges (jt_at 0.02 0.02 1) +double_1 (jt_at 0 0.18 0) jt_edge))
(assert-true "a bar let down on its edge is held up by the edges of two ridges, 14 cm high, none of its corners near" (< (const (n2d 0.158)) (second (. jt_world :place jt_bar)) (const (n2d 0.172))))
(defq jt_tiles (map (# (list (jt_at (* %0 0.5) -1 0) (jt_at 0.25 1 1) :nil)) '(-2.0 -1.0 0.0 1.0 2.0 3.0 4.0 5.0 6.0)) jt_world (. (Jointed) :solids jt_tiles) jt_box (. jt_world :part (jt_at -0.6 0.1 0) (jt_at 0.1 0.1 0.1) +double_1))
(. (. jt_world :shapes jt_box (list (list (jt_at 0 0 0) (jt_at 0.1 0.1 0.1) :nil +double_1/10))) :step jt_dt)
(. jt_world :kick jt_box (jt_at 2 0 0))
(jt-run jt_world 3)
(assert-true "it slides as far as it should over a floor of many boxes, no seam stops it" (jt_near (first (. jt_world :place jt_box)) 1.44 0.15))
(assert-true "and stays flat" (jt_near (second (. jt_world :place jt_box)) 0.1 0.001))

;parts meet each other, but those a joint holds together
(defq jt_world (. (Jointed) :solids jt_ground) jt_low (. jt_world :part (jt_at 0 0.1 0) (jt_at 0.2 0.1 0.2) +double_3) jt_high (. jt_world :part (jt_at 0.1 0.32 0) (jt_at 0.2 0.1 0.2) +double_2))
(jt-run jt_world 3)
(assert-true "a box lies on a box" (jt_near (second (. jt_world :place jt_high)) 0.3 0.003))
(assert-true "the low one pressed by both, and by the floor for both" (jt_near (. jt_world :press jt_low) 68.7 4))
(defq jt_world (Jointed (jt_at 0 0 0)) jt_a (. jt_world :part (jt_at 0 0 0) (jt_at 0.2 0.1 0.2) +double_1) jt_b (. jt_world :part (jt_at 0.1 0 0) (jt_at 0.2 0.1 0.2) +double_1))
(. jt_world :hinge jt_a jt_b (jt_at 0.05 0 0) (jt_at 0 1 0))
(jt-run jt_world 1)
(assert-true "two held by a joint are let be in each other" (jt_near (first (. jt_world :place jt_b)) 0.1 0.0001))

;a part of more shapes than one, each with a grip of its own
(defun jt-slid (grip)
	; (jt-slid grip) -> metres down a slope in 2 seconds
	(defq world (. (Jointed) :solids jt_hill) sled (. world :part (nums-scale jt_up (const (n2d 0.15))) (jt_at 0.2 0.1 0.2) +double_3 jt_lean) from (. world :place sled))
	(. world :shapes sled (map (# (list (jt_at %0 -0.1 0) (jt_at 0.04 0.04 0.2) :nil (n2d grip))) '(-0.15 0.15)))
	(jt-run world 2)
	(vec-dist from (. world :place sled)))
(assert-true "on runners of rubber it stays on a slope" (< (jt-slid 0.9) jt_hair))
(assert-true "and of steel it goes down it" (> (jt-slid 0.1) +double_1))

;a part that nothing moves goes as it is sent, and what it meets gives way to it
(defq jt_world (. (Jointed) :solids jt_ground) jt_lift (. jt_world :part (jt_at 0 0.5 0) (jt_at 0.5 0.1 0.5) +double_0) jt_load (. jt_world :part (jt_at 0 0.8 0) (jt_at 0.2 0.2 0.2) +double_2)
	jt_still (. jt_world :part (jt_at 5 -0.5 0) (jt_at 0.5 0.1 0.5) +double_0))
(. jt_world :send jt_lift (jt_at 0 0.5 0) (quat-unity) (jt_at 0 0.5 0) (jt_at 0 0 0))
(jt-run jt_world 1)
(assert-true "a lift goes up as it was sent, its load no weight to it" (< (vec-dist (. jt_world :place jt_lift) (jt_at 0 1 0)) (const (n2d 0.002))))
(assert-true "and its load goes with it" (< (vec-dist (. jt_world :place jt_load) (jt_at 0 1.3 0)) +double_1/20))
(assert-list-eq "one that was not sent, in the ground, is where it was to the bit" '(:t :t) (list (every (const eql) (. jt_world :place jt_still) (jt_at 5 -0.5 0)) (= (. jt_world :press jt_still) +double_0)))

;a part of another world falls for nothing and stands on nothing, and what runs
;into it is met by all that is behind it, and moves it as little as that
(defun jt-away (mass)
	; (jt-away mass) -> (its_speed other_speed high)
	(defq jt_world (. (Jointed) :solids jt_ground) jt_box (. jt_world :part (jt_at 0 0.1 0) (jt_at 0.1 0.1 0.1) +double_1) jt_other (. jt_world :part (jt_at 0 0.1 0.3) (jt_at 0.1 0.1 0.1) +double_1))
	(. jt_world :away jt_other mass)
	(. jt_world :kick jt_box (jt_at 0 0 2))
	(times 15 (. jt_world :step jt_dt))
	(list (third (. jt_world :vel jt_box)) (third (. jt_world :vel jt_other)) (second (. jt_world :place jt_other))))
(bind '(jt_slow jt_shoved jt_high) (jt-away (const (n2d 20))))
(assert-true "one far heavier than what hits it hardly moves" (< +double_0 jt_shoved (const (n2d 0.15))))
(assert-true "and stops it" (< (abs jt_slow) +double_1/5))
(assert-true "it does not fall, or stand" (< (abs (- jt_high +double_1/10)) jt_hair))
(assert-true "one no heavier is sent on" (> (second (jt-away +double_1)) jt_apart))
(assert-eq "one that gives nothing is as it was" 0 (n2i (* (second (jt-away +double_0)) (const (n2d 1000000)))))

;a wheel turns as fast as it is told, whatever its angle, and what it is on goes
(defq jt_world (. (Jointed) :solids jt_ground) jt_cart (. jt_world :part (jt_at 0 0.3 0) (jt_at 0.2 0.05 0.4) +double_8)
	jt_wheels (map (lambda ((x z))
			(defq wheel (. jt_world :part (jt_at x 0.15 z) (jt_at 0.03 0.1 0.1) +double_1))
			(. jt_world :shapes wheel (map (# (list (jt_at 0 0 0) (jt_at 0.03 0.106 0.106) (quat-axis-angle (jt_at 1 0 0) (n2d %0)) +double_1)) '(0.0 0.5236 1.0472)))
			(. jt_world :hinge jt_cart wheel (jt_at x 0.15 z) (jt_at 1 0 0))) '((-0.3 -0.3) (0.3 -0.3) (-0.3 0.3) (0.3 0.3))))
(each (# (. jt_world :roll %0 +double_10 +double_10)) jt_wheels)
(jt-run jt_world 3)
(assert-true "a cart goes as its wheels turn" (< (const (n2d 1.3)) (third (. jt_world :vel jt_cart)) (const (n2d 1.7))))
;braked on a slope of 17 degrees or so it stays there: the ground turned at gravity's
;pull, that is all a slope is to it
(each (# (. jt_world :roll %0 +double_0 +double_10)) jt_wheels)
(def jt_world :pull (jt_at 0 -9.4 -2.8))
(times 60 (. jt_world :step (const (/ +double_1 (n2d 60)))))
(defq jt_braked (. jt_world :place jt_cart))
(times 120 (. jt_world :step (const (/ +double_1 (n2d 60)))))
(assert-true "with its brakes on it does not creep down a slope" (< (vec-dist jt_braked (. jt_world :place jt_cart)) (const (n2d 0.02))))

;its native code is made here for each CPU this machine has the translator to,
;and no piece of it is more than a function may be: an x86_64's is half as big again as an
;ARM64's, and one too big there runs well here
(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
(defq jt_vp "tests/scratch/jointed.vp" jt_least 1024)
(save (first (sv-kernel-source (shader-full (shader-load "lib/physics/jointed.shader")) "jointed")) jt_vp)
(within-compile-env (lambda ()
	(defq jt_texts (map (# ((get 'vp-entry-text) %0)) (vp-compile jt_vp)))
	(each (lambda ((cpu abi))
			(defq jt_trans (trans-name cpu abi) name (cat "its native code fits, " (str cpu) " " (str abi)))
			(if (> (age (cat (load-path) jt_trans)) 0)
				(assert-true name (every (# (< jt_least (length ((ffi jt_trans) %0)) 0xffff)) jt_texts))
				(test-skip name "no translator to it here")))
		'((x86_64 AMD64) (x86_64 WIN64) (arm64 ARM64)))))
(pii-remove jt_vp)
