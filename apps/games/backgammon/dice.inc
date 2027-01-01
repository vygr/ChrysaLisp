;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon's dice: how one is made, and how it goes. Each side has two, that wait in
; the tray on the left. Thrown, one flies out over the bar, bounces and rolls to
; where it lies in the other half, and when it has been used goes back.
;
; Where it is at any time is by how much of its way is gone, no state kept of it: it turns
; as it would by rolling so far, and is as high as its lowest corner has it then, over the
; bounce it is in. So it lies on the side that the throw is, whatever way it came.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "lib/math/scalar.inc")
(import "lib/nest/shape.inc")
(import "./rules.inc")

(defq
	;half a die, how round its edges are, how big a pip is and how far from the middle of a side, and how far out
	;the middle of what cuts it
	+die_half 6.5d +die_round 1.5d +pip_big 1.5d +pip_off 3.3d +pip_out 7.1d
	;where they wait, and where the floor there is
	+die_wait_x 221d +die_wait_z 84d +die_wait_next 19d +die_wait_down -15d
	;how long a throw takes, and one who goes back, us, and how high he goes
	+die_time 1350000 +die_back_time 550000 +die_back_high 42d
	;the bounces of a throw: till how much of it each is, and how high
	+die_bounces ''((0.3d 62d) (0.62d 34d) (0.82d 11d) (0.93d 3d))
	;how much it turns the other ways as it goes, for each so far
	+die_tumble 0.031d)

;one die: what it shows, where it was and is to be, each a place and a turn, when it began and how long it takes, and is
;it thrown
(enums +die 0
	(enum face from to began takes thrown))

(defq *die_faces* (list (quat-unity) (quat-axis-angle (doubles 0d 0d 1d) +double_hpi) (quat-axis-angle (doubles 1d 0d 0d) (neg +double_hpi))
		(quat-axis-angle (doubles 1d 0d 0d) +double_hpi) (quat-axis-angle (doubles 0d 0d 1d) (neg +double_hpi)) (quat-axis-angle (doubles 1d 0d 0d) +double_pi))
	*die_ways* (list (doubles 1d 0d 0d) (doubles 0d 1d 0d) (doubles 0d 0d 1d)))

(defun die-face (face)
	; (die-face face) -> quat
	;the turn that has a side on top
	(elem-get *die_faces* (dec face)))

(defun die-made (body pip)
	; (die-made stuff stuff) -> shape
	;a block with its pips cut out of it, two sides that are opposite seven together
	(defq cuts (list) a +pip_off spots (list '((0d 0d)) (list (list a a) (list (neg a) (neg a))) (list (list a a) '(0d 0d) (list (neg a) (neg a)))
		(list (list a a) (list a (neg a)) (list (neg a) a) (list (neg a) (neg a)))))
	(setq spots (cat spots (list (push (cat (last spots)) '(0d 0d))) (list (push (cat (last spots)) (list a 0d) (list (neg a) 0d)))))
	(each (lambda (pips)
			(defq back (quat-conj (die-face (inc (!)))))
			(each (lambda ((x z))
					(push cuts (nest-shape (nest-part +nest_kind_ball pip (list +pip_big) (quat-vec3-rot back (doubles x +pip_out z)))))) pips)) spots)
	(nest-solid (list (nest-shape (nest-part +nest_kind_box body (list (- +die_half +die_round) (- +die_half +die_round) (- +die_half +die_round)) :nil :nil :nil :nil +die_round))) cuts))

(defun die-stands (turn)
	; (die-stands quat) -> double
	;how high the middle of a die turned so is, its lowest corner on the floor
	(defq inner (const (- +die_half +die_round)))
	(reduce (# (+ %0 (* (abs (second (quat-vec3-rot turn %1))) inner))) *die_ways* +die_round))

(defun die-waits (black num face)
	; (die-waits :t|:nil num face) -> (place turn)
	;where one waits, as it was
	(defq z (+ +die_wait_z (* (n2d num) +die_wait_next)))
	(list (doubles +die_wait_x (const (+ +die_wait_down +die_half)) (if black z (neg z))) (die-face face)))

(defun die-lies (seed throws num face)
	; (die-lies seed throws num face) -> (place turn)
	;where one lies as it was thrown, the same for the same throw
	(defq state (dice-mixed (+ (dice-mixed (+ seed throws)) num)) part (# (/ (n2d (logand (>>> state %0) 0xffff)) 65536d)))
	(list (doubles (- -64d (* 62d (n2d num)) (* 26d (part 0))) +die_half (- (* 8d (part 16)) 4d))
		(quat-mul (quat-axis-angle (const (doubles 0d 1d 0d)) (* (part 32) +double_2pi)) (die-face face))))

(defun die-thrown-at (die part)
	; (die-thrown-at die part) -> (place turn)
	(enum-bind +die die face from to)
	(defq left (- 1d part) gone (- 1d (* left left)) x0 (first (first from)) x1 (first (first to)) x (+ x0 (* (- x1 x0) gone))
		z1 (third (first to)) z (+ z1 (* (- (third (first from)) z1) left left left left left)) off (- x x1)
		turn (quat-mul (quat-axis-angle (const (doubles 0d 0d 1d)) (neg (/ off (const (* +die_half 1.3d)))))
			(quat-mul (quat-axis-angle (const (doubles 1d 0d 0d)) (* off +die_tumble (if (> z1 0d) 1d -1d))) (second to)))
		began 0d high 0d)
	(some (lambda ((till up))
			(when (< part till)
				(defq k (/ (- part began) (- till began)))
				(setq high (* up 4d k (- 1d k))))
			(setq began till)
			(< part till))
		+die_bounces)
	;out of the tray first
	(defq floor_at (if (> x 200d) (* +die_wait_down (- 1d (min 1d (* part 30d)))) 0d))
	(list (doubles x (+ floor_at high (die-stands turn)) z) turn))

(defun die-back-at (die part)
	; (die-back-at die part) -> (place turn)
	(enum-bind +die die face from to)
	(defq k (ease-unit part) off (- (* 2d k) 1d))
	(list (nums-add (nums-add (nums-scale (first from) (- 1d k)) (nums-scale (first to) k)) (doubles 0d (* +die_back_high (- 1d (* off off))) 0d))
		(quat-slerp (second from) (second to) k)))

(defun die-at (die now)
	; (die-at die now) -> (place turn)
	(enum-bind +die die face from to began takes thrown)
	(defq part (if (= takes 0) 1d (min 1d (/ (n2d (- now began)) (n2d takes)))))
	(cond ((>= part 1d) to) (thrown (die-thrown-at die part)) ((die-back-at die part))))

(defun die-going? (die now)
	; (die-going? die now) -> :t | :nil
	(< now (+ (elem-get die +die_began) (elem-get die +die_takes))))
