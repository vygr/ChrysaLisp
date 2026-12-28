(report-header "Compound bodies")

(import "lib/physics/collide.inc")
(import "lib/physics/move.inc")
(import "lib/physics/bake.inc")
(import "lib/consts/numbers.inc")

;the one type of the bodies here
(bits +type 0
	(bit a))

(defq +tc_close (n2d 0.0001))
(defun tc-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tc-near? (a b) (< (reduce max (map (# (abs (- %0 %1))) a b) +double_0) +tc_close))

;a thing of two parts: a box of a turn of its own out on x, a ball out
;the other way, each its bound baked, the owner the thing
(defq tc_fit (quat-axis-angle (tc-at 1 0 0) (const (n2d 0.4))) tc_quarter (quat-axis-angle (tc-at 0 0 1) (* +double_pi +double_1/2))
	tc_world (Collide +double_4) tc_centre (tc-at 50 50 50)
	tc_box (. tc_world :attach :thing tc_centre (tc-at 2 0 0) (list :box +double_1 +double_1/2 +double_1/4) +type_a :nil :nil tc_fit)
	tc_ball (. tc_world :attach :thing tc_centre (tc-at -2 0 0) (list :sphere +double_1) +type_a))
(assert-true "a part of a turn of its own, turned so" (eql (str (. tc_world :turned tc_box)) (str tc_fit)))
(assert-true "a part of none, not turned" (not (. tc_world :turned tc_ball)))
(. tc_world :move_owner :thing (tc-at 50 50 50) tc_quarter)
(assert-true "the thing turned, its part's turn after the thing's"
	(eql (str (. tc_world :turned tc_box)) (str (quat-mul tc_quarter tc_fit))))
(assert-true "and the other part the thing's" (eql (str (. tc_world :turned tc_ball)) (str tc_quarter)))
(assert-true "each part at its offset turned with the thing"
	(and (tc-near? (. tc_world :centre tc_box) (tc-at 50 52 50)) (tc-near? (. tc_world :centre tc_ball) (tc-at 50 48 50))))
(. tc_world :move_owner :thing (tc-at 60 50 50))
(assert-true "moved and not turned, the turn kept"
	(and (tc-near? (. tc_world :centre tc_box) (tc-at 60 52 50))
		(eql (str (. tc_world :turned tc_box)) (str (quat-mul tc_quarter tc_fit)))))
(bind '(tc_lo tc_hi) (. tc_world :aabb_owner :thing))
(assert-true "the thing's box over both parts" (and (<= (second tc_lo) (const (n2d 47))) (>= (second tc_hi) (const (n2d 53)))))

;one body moves the thing: a hit off its middle spins it, one through its
;middle does not
(defun tc-mover ()
	(defq m (Mover) a (. m :add (tc-at 0 0 0) (tc-at 0 0 0) (doubles +double_0 +double_0 +double_0 +double_1 +double_0 +double_0 +double_0))
		b (. m :add (tc-at 3 0 0) (tc-at -2 0 0)))
	(. m :set a :gyre +double_1)
	m)
(defun tc-spin (m) (slice (first (get :spins m)) +whirl_rate_first +whirl_turn_first))
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) +double_0 +double_0 +double_0 :nil (tc-at 1 0 0))
(assert-true "hit through its middle, no spin" (tc-near? (tc-spin tc_m) (tc-at 0 0 0)))
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) +double_0 +double_0 +double_0 :nil (tc-at 1 1 0))
(defq tc_w (tc-spin tc_m))
(assert-true "hit off its middle, it spins" (> (abs (third tc_w)) +tc_close))
(assert-true "about the way across the hit and the arm" (and (< (abs (first tc_w)) +tc_close) (< (abs (second tc_w)) +tc_close)))
(assert-true "the way a push there turns it" (> (third tc_w) +double_0))
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) +double_0 +double_0 +double_0 :nil (tc-at 1 -1 0))
(assert-true "hit the other side of its middle, the other way" (< (third (tc-spin tc_m)) +double_0))
(defq tc_m (tc-mover))
(. tc_m :set 0 :gyre +double_0)
(. tc_m :hit 0 1 (tc-at 1 0 0) +double_0 +double_0 +double_0 :nil (tc-at 1 1 0))
(assert-true "of no gyre, no spin" (tc-near? (tc-spin tc_m) (tc-at 0 0 0)))

;the two together: the thing's body spun by a hit, stepped, its parts
;turned with it
(defq tc_m (tc-mover))
(. tc_m :hit 0 1 (tc-at 1 0 0) +double_0 +double_0 +double_0 :nil (tc-at 1 1 0))
(times 30 (. tc_m :step (/ +double_1 (const (n2d 60)))))
(defq tc_turn (slice (first (get :spins tc_m)) +whirl_turn_first +whirl_size))
(. tc_world :move_owner :thing (tc-at 60 50 50) tc_turn)
(assert-true "the thing turned by its spin, its part with it"
	(eql (str (. tc_world :turned tc_box)) (str (quat-mul tc_turn tc_fit))))
(assert-true "and it has turned" (not (tc-near? tc_turn (doubles +double_1 +double_0 +double_0 +double_0))))
