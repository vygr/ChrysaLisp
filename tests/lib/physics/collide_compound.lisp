(report-header "Compound bodies")

(import "lib/physics/collide.inc")
(import "lib/physics/move.inc")
(import "lib/physics/bake.inc")
(import "lib/consts/numbers.inc")

;the one type of the bodies here
(bits +type 0
	(bit a))

(defq +tc_close 0.0001d)
(defun tc-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tc-near? (a b) (< (reduce max (map (# (abs (- %0 %1))) a b) 0d) +tc_close))

;a thing of two parts: a box of a turn of its own out on x, a ball out
;the other way, each its bound baked, the owner the thing
(defq tc_fit (quat-axis-angle (tc-at 1 0 0) 0.4d) tc_quarter (quat-axis-angle (tc-at 0 0 1) (* +double_pi 0.5d))
	tc_world (Collide 4d) tc_centre (tc-at 50 50 50)
	tc_box (. tc_world :attach :thing tc_centre (tc-at 2 0 0) (list :box 1d 0.5d 0.25d) +type_a :nil :nil tc_fit)
	tc_ball (. tc_world :attach :thing tc_centre (tc-at -2 0 0) (list :sphere 1d) +type_a))
(assert-list-eq "a part of a turn of its own, turned so, a part of none, not turned" '(:t :t) (list
	(eql (str (. tc_world :turned tc_box)) (str tc_fit))
	(not (. tc_world :turned tc_ball))))
(. tc_world :move_owner :thing (tc-at 50 50 50) tc_quarter)
(assert-true "each part at its offset turned with the thing"
	(and (tc-near? (. tc_world :centre tc_box) (tc-at 50 52 50)) (tc-near? (. tc_world :centre tc_ball) (tc-at 50 48 50))))
(. tc_world :move_owner :thing (tc-at 60 50 50))
(assert-true "moved and not turned, the turn kept"
	(and (tc-near? (. tc_world :centre tc_box) (tc-at 60 52 50))
		(eql (str (. tc_world :turned tc_box)) (str (quat-mul tc_quarter tc_fit)))))
(bind '(tc_lo tc_hi) (. tc_world :aabb_owner :thing))
(assert-true "the thing's box over both parts" (and (<= (second tc_lo) 47d) (>= (second tc_hi) 53d)))

;one body moves the thing: a hit off its middle spins it, one through its
;middle does not
(defun tc-mover ()
	(defq m (Mover) a (. m :add (tc-at 0 0 0) (tc-at 0 0 0) (doubles 0d 0d 0d 1d 0d 0d 0d))
		b (. m :add (tc-at 3 0 0) (tc-at -2 0 0)))
	(. m :set a :gyre 1d)
	m)
(defun tc-spin (m) (slice (first (get :spins m)) +whirl_rate_first +whirl_turn_first))
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) 0d 0d 0d :nil (tc-at 1 0 0))
(assert-true "hit through its middle, no spin" (tc-near? (tc-spin tc_m) (tc-at 0 0 0)))
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) 0d 0d 0d :nil (tc-at 1 1 0))
(defq tc_w (tc-spin tc_m))
(assert-list-eq "about the way across the hit and the arm, the way a push there turns it" '(:t :t) (list
	(and (< (abs (first tc_w)) +tc_close) (< (abs (second tc_w)) +tc_close) :t)
	(> (third tc_w) 0d)))
(defq tc_m (tc-mover))
(. tc_m :set 0 :gyre 0d)
(. tc_m :hit 0 1 (tc-at 1 0 0) 0d 0d 0d :nil (tc-at 1 1 0))
(assert-true "of no gyre, no spin" (tc-near? (tc-spin tc_m) (tc-at 0 0 0)))

;the two together: the thing's body spun by a hit, stepped, its parts
;turned with it
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) 0d 0d 0d :nil (tc-at 1 1 0))
(times 30 (. tc_m :step (/ 1d 60d)))
(defq tc_turn (slice (first (get :spins tc_m)) +whirl_turn_first +whirl_size))
(. tc_world :move_owner :thing (tc-at 60 50 50) tc_turn)
(assert-list-eq "the thing turned by its spin, its part with it, and it has turned" '(:t :t) (list
	(eql (str (. tc_world :turned tc_box)) (str (quat-mul tc_turn tc_fit)))
	(not (tc-near? tc_turn (doubles 1d 0d 0d 0d)))))
