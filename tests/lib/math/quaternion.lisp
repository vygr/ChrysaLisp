(report-header "Quaternions")

(import "lib/math/quaternion.inc")
(import "lib/math/matrix.inc")
(import "lib/consts/numbers.inc")

;near, every element, and the ways and turns the tests use
(defq +q_eps (/ 1d 1000000000d)
	q_near (lambda (a b) (< (reduce max (map (lambda (x y) (abs (- x y))) a b) 0d) +q_eps))
	q_x (doubles 1d 0d 0d) q_y (doubles 0d 1d 0d)
	q_z (doubles 0d 0d 1d)
	q_quarter_z (quat-axis-angle q_z (/ +double_pi 2d))
	q_quarter_x (quat-axis-angle q_x (/ +double_pi 2d))
	q_odd (quat-unit (doubles 3d 1d -2d 5d))
	q_v (doubles 2d -1d 3d))

;the turn that is none, and a turn and its way back
(assert-list-eq "unity times q is q, q times its conj is unity, unity turns nothing" '(:t :t :t) (list
	(if (q_near (quat-mul (quat-unity) q_odd) q_odd) :t)
	(if (q_near (quat-mul q_odd (quat-conj q_odd)) (quat-unity)) :t)
	(if (q_near (quat-vec3-rot (quat-unity) q_v) q_v) :t)))

;a quarter turn about z takes x to y, y to -x
(assert-true "a buffer of two, into an out"
	(q_near (quat-vec3-rot q_quarter_z (cat q_x q_y) (doubles 0d 0d 0d 0d 0d 0d))
		(doubles 0d 1d 0d -1d 0d 0d)))

;the product turns by the second then the first
(assert-true "product is one turn then the other"
	(q_near (quat-vec3-rot (quat-mul q_quarter_x q_quarter_z) q_v)
		(quat-vec3-rot q_quarter_x (quat-vec3-rot q_quarter_z q_v))))
(assert-true "product into its own first"
	(q_near (quat-mul (cat q_quarter_x) q_quarter_z (defq q_out (cat q_quarter_x))) (quat-mul q_quarter_x q_quarter_z)))

;the matrix turns as the quaternion does
(assert-true "matrix of q turns as q"
	(q_near (mat4x4-vec3-mul (quat-mat4x4 q_odd) q_v) (quat-vec3-rot q_odd q_v)))

;the shortest turn from one way to another, and of opposite ways
(defq q_w (doubles (/ 3d 5d) 0d (/ -4d 5d)))
(assert-true "between v and w" (q_near (quat-vec3-rot (quat-between (nums-scale q_v (recip (sqrt (nums-dot q_v q_v)))) q_w)
		(nums-scale q_v (recip (sqrt (nums-dot q_v q_v))))) q_w))
(assert-true "between x and -x" (q_near (quat-vec3-rot (quat-between q_x (nums-scale q_x -1d)) q_x)
	(nums-scale q_x -1d)))

;slerp, its ends and the middle of a quarter turn
(assert-list-eq "slerp 0, slerp 1, slerp half a quarter" '(:t :t :t) (list
	(if (q_near (quat-slerp (quat-unity) q_quarter_z 0d) (quat-unity)) :t)
	(if (q_near (quat-slerp (quat-unity) q_quarter_z 1d) q_quarter_z) :t)
	(if (q_near (quat-slerp (quat-unity) q_quarter_z 0.5d)
	(quat-axis-angle q_z (/ +double_pi 4d))) :t)))
(assert-true "angle of a quarter" (< (abs (- (quat-angle (quat-unity) q_quarter_z) (/ +double_pi 2d))) +q_eps))

;toward, held to a rate, and all the way when near
(assert-true "toward no more than most" (< (abs (- (quat-angle (quat-unity)
	(quat-toward (quat-unity) q_quarter_z (/ 1d 10d))) (/ 1d 10d))) +q_eps))
(assert-true "toward all the way" (q_near (quat-toward (quat-unity) q_quarter_z 2d) q_quarter_z))

;a frame: -z to forward, y round to up across it, and up the other way
(defq q_f (doubles (/ 3d 5d) 0d (/ -4d 5d)) q_frame (quat-frame q_f q_y))
(assert-list-eq "frame forward, frame up" '(:t :t) (list
	(if (q_near (quat-vec3-rot q_frame (nums-scale q_z -1d)) q_f) :t)
	(if (q_near (quat-vec3-rot q_frame q_y) q_y) :t)))
(defq q_frame (quat-frame (nums-scale q_z -1d) (nums-scale q_y -1d)))
(assert-list-eq "frame upside down, frame upside down forward" '(:t :t) (list
	(if (q_near (quat-vec3-rot q_frame q_y) (nums-scale q_y -1d)) :t)
	(if (q_near (quat-vec3-rot q_frame (nums-scale q_z -1d)) (nums-scale q_z -1d)) :t)))

;the natives refuse what is not theirs
(assert-error "mul of three" (quat-mul q_x q_odd) {(quat-mul qa qb [out]) wrong_types})
(assert-error "rot of four" (quat-vec3-rot q_odd (doubles 0d 0d 0d 0d)) {(quat-vec3-rot q v [out]) wrong_types})
(assert-error "rot into short" (quat-vec3-rot q_odd q_v (doubles 0d)) {(quat-vec3-rot q v [out]) wrong_types})

;instances turned and moved in place, each its place and its turn, the
;rest of it left: one at a time by the turn of a place and the product of
;two turns
(defun q-rand () (- (/ (n2d (random 200001)) 100000d) 1d))
(defq q_insts (floats) q_stride 11 q_turn (vec-norm (doubles (q-rand) (q-rand) (q-rand) (q-rand))) q_by (doubles 5d -3d 40d))
(times 7 (defq q_own (vec-norm (doubles (q-rand) (q-rand) (q-rand) (q-rand))))
	(setq q_insts (cat q_insts (nums-convert (cat (doubles (* (q-rand) 9d) (* (q-rand) 9d) (* (q-rand) 9d) (q-rand))
		(slice q_own 1 4) (slice q_own 0 1) (doubles (q-rand) (q-rand) (q-rand))) (floats)))))
(defq q_bad (list) q_was (cat q_insts) q_out (quat-place q_insts q_stride q_by q_turn))
(assert-true "instances, the same given back" (eql q_out q_insts))
(each! (lambda ()
		(defq i (* (!) q_stride) was (nums-convert (slice q_was i (+ i q_stride)) (doubles)) now (nums-convert (slice q_insts i (+ i q_stride)) (doubles))
			turned (quat-mul q_turn (cat (slice was 7 8) (slice was 4 7))))
	(unless (every (# (< (abs (- %0 %1)) 0.00001d)) now
			(cat (nums-add (quat-vec3-rot q_turn (slice was 0 3)) q_by) (slice was 3 4) (slice turned 1 4) (slice turned 0 1) (slice was 8 11)))
		(push q_bad (!))))
	'() 0 7)
(assert-list-eq "each its place, its turn, the rest left" '() q_bad)
(assert-true "none, nothing done" (eql (quat-place (floats) 8 q_by q_turn) (floats)))
(assert-error "instances and a part" (quat-place (floats 1f) 8 q_by q_turn) {(quat-place insts stride p q) wrong_types})
(assert-error "a stride with no room for a turn" (quat-place (cat q_was) 7 q_by q_turn) {(quat-place insts stride p q) wrong_types})
(assert-error "instances of doubles" (quat-place (nums-convert q_was (doubles)) q_stride q_by q_turn) {(quat-place insts stride p q) wrong_types})

;a thing's model matrix made in one is the three of it multiplied
(assert-true "a model matrix, turned, so big, at a place" (q_near
	(quat-model q_odd 7d 10d -3d 5d)
	(mat4x4-mul (mat4x4-translate 10d -3d 5d) (mat4x4-mul (quat-mat4x4 q_odd) (mat4x4-scale 7d 7d 7d)))))
