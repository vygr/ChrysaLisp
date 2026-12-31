(report-header "Quaternions")

(import "lib/math/quaternion.inc")
(import "lib/math/matrix.inc")
(import "lib/consts/numbers.inc")

;near, every element, and the ways and turns the tests use
(defq +q_eps (/ +double_1 (n2d 1000000000))
	q_near (lambda (a b) (< (reduce max (map (lambda (x y) (abs (- x y))) a b) +double_0) +q_eps))
	q_x (doubles +double_1 +double_0 +double_0) q_y (doubles +double_0 +double_1 +double_0)
	q_z (doubles +double_0 +double_0 +double_1)
	q_quarter_z (quat-axis-angle q_z (/ +double_pi +double_2))
	q_quarter_x (quat-axis-angle q_x (/ +double_pi +double_2))
	q_odd (quat-unit (doubles +double_3 +double_1 +double_-2 +double_5))
	q_v (doubles +double_2 +double_-1 +double_3))

;the turn that is none, and a turn and its way back
(assert-list-eq "unity times q is q, q times its conj is unity, unity turns nothing" '(:t :t :t) (list
	(if (q_near (quat-mul (quat-unity) q_odd) q_odd) :t)
	(if (q_near (quat-mul q_odd (quat-conj q_odd)) (quat-unity)) :t)
	(if (q_near (quat-vec3-rot (quat-unity) q_v) q_v) :t)))

;a quarter turn about z takes x to y, y to -x
(assert-true "a buffer of two, into an out"
	(q_near (quat-vec3-rot q_quarter_z (cat q_x q_y) (doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0))
		(doubles +double_0 +double_1 +double_0 +double_-1 +double_0 +double_0)))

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
(defq q_w (doubles (/ +double_3 +double_5) +double_0 (/ +double_-4 +double_5)))
(assert-true "between v and w" (q_near (quat-vec3-rot (quat-between (nums-scale q_v (recip (sqrt (nums-dot q_v q_v)))) q_w)
		(nums-scale q_v (recip (sqrt (nums-dot q_v q_v))))) q_w))
(assert-true "between x and -x" (q_near (quat-vec3-rot (quat-between q_x (nums-scale q_x +double_-1)) q_x)
	(nums-scale q_x +double_-1)))

;slerp, its ends and the middle of a quarter turn
(assert-list-eq "slerp 0, slerp 1, slerp half a quarter" '(:t :t :t) (list
	(if (q_near (quat-slerp (quat-unity) q_quarter_z +double_0) (quat-unity)) :t)
	(if (q_near (quat-slerp (quat-unity) q_quarter_z +double_1) q_quarter_z) :t)
	(if (q_near (quat-slerp (quat-unity) q_quarter_z +double_1/2)
	(quat-axis-angle q_z (/ +double_pi +double_4))) :t)))
(assert-true "angle of a quarter" (< (abs (- (quat-angle (quat-unity) q_quarter_z) (/ +double_pi +double_2))) +q_eps))

;toward, held to a rate, and all the way when near
(assert-true "toward no more than most" (< (abs (- (quat-angle (quat-unity)
	(quat-toward (quat-unity) q_quarter_z (/ +double_1 +double_10))) (/ +double_1 +double_10))) +q_eps))
(assert-true "toward all the way" (q_near (quat-toward (quat-unity) q_quarter_z +double_2) q_quarter_z))

;a frame: -z to forward, y round to up across it, and up the other way
(defq q_f (doubles (/ +double_3 +double_5) +double_0 (/ +double_-4 +double_5)) q_frame (quat-frame q_f q_y))
(assert-list-eq "frame forward, frame up" '(:t :t) (list
	(if (q_near (quat-vec3-rot q_frame (nums-scale q_z +double_-1)) q_f) :t)
	(if (q_near (quat-vec3-rot q_frame q_y) q_y) :t)))
(defq q_frame (quat-frame (nums-scale q_z +double_-1) (nums-scale q_y +double_-1)))
(assert-list-eq "frame upside down, frame upside down forward" '(:t :t) (list
	(if (q_near (quat-vec3-rot q_frame q_y) (nums-scale q_y +double_-1)) :t)
	(if (q_near (quat-vec3-rot q_frame (nums-scale q_z +double_-1)) (nums-scale q_z +double_-1)) :t)))

;the natives refuse what is not theirs
(assert-error "mul of three" (quat-mul q_x q_odd) {(quat-mul qa qb [out]) wrong_types})
(assert-error "rot of four" (quat-vec3-rot q_odd (doubles +double_0 +double_0 +double_0 +double_0)) {(quat-vec3-rot q v [out]) wrong_types})
(assert-error "rot into short" (quat-vec3-rot q_odd q_v (doubles +double_0)) {(quat-vec3-rot q v [out]) wrong_types})

;instances turned and moved in place, each its place and its turn, the
;rest of it left: one at a time by the turn of a place and the product of
;two turns
(defun q-rand () (- (/ (n2d (random 200001)) (const (n2d 100000))) +double_1))
(defq q_insts (floats) q_stride 11 q_turn (vec-norm (doubles (q-rand) (q-rand) (q-rand) (q-rand))) q_by (doubles +double_5 +double_-3 (const (n2d 40))))
(times 7 (defq q_own (vec-norm (doubles (q-rand) (q-rand) (q-rand) (q-rand))))
	(setq q_insts (cat q_insts (nums-convert (cat (doubles (* (q-rand) +double_9) (* (q-rand) +double_9) (* (q-rand) +double_9) (q-rand))
		(slice q_own 1 4) (slice q_own 0 1) (doubles (q-rand) (q-rand) (q-rand))) (floats)))))
(defq q_bad (list) q_was (cat q_insts) q_out (quat-place q_insts q_stride q_by q_turn))
(assert-true "instances, the same given back" (eql q_out q_insts))
(each! (lambda ()
		(defq i (* (!) q_stride) was (nums-convert (slice q_was i (+ i q_stride)) (doubles)) now (nums-convert (slice q_insts i (+ i q_stride)) (doubles))
			turned (quat-mul q_turn (cat (slice was 7 8) (slice was 4 7))))
	(unless (every (# (< (abs (- %0 %1)) (const (n2d 0.00001)))) now
			(cat (nums-add (quat-vec3-rot q_turn (slice was 0 3)) q_by) (slice was 3 4) (slice turned 1 4) (slice turned 0 1) (slice was 8 11)))
		(push q_bad (!))))
	'() 0 7)
(assert-list-eq "each its place, its turn, the rest left" '() q_bad)
(assert-true "none, nothing done" (eql (quat-place (floats) 8 q_by q_turn) (floats)))
(assert-error "instances and a part" (quat-place (floats +float_1) 8 q_by q_turn) {(quat-place insts stride p q) wrong_types})
(assert-error "a stride with no room for a turn" (quat-place (cat q_was) 7 q_by q_turn) {(quat-place insts stride p q) wrong_types})
(assert-error "instances of doubles" (quat-place (nums-convert q_was (doubles)) q_stride q_by q_turn) {(quat-place insts stride p q) wrong_types})

;a thing's model matrix made in one is the three of it multiplied
(assert-true "a model matrix, turned, so big, at a place" (q_near
	(quat-model q_odd +double_7 +double_10 +double_-3 +double_5)
	(mat4x4-mul (mat4x4-translate +double_10 +double_-3 +double_5) (mat4x4-mul (quat-mat4x4 q_odd) (mat4x4-scale +double_7 +double_7 +double_7)))))
