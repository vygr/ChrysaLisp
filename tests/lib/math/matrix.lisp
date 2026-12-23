(report-header "Matrix: the 3x2 of the plane, boxes, lines against them")

(import "lib/math/matrix.inc")

(defun mx-near? (a b) (every (# (< (abs (- %0 %1)) 0.001)) a b))

;+mat3x2_unity is the matrix of no change, held once, and a matrix is
;always given, :nil is not one
(defq mx_t (mat3x2-translate 10 20) mx_u +mat3x2_unity)
(assert-eq "no change is 1 0 0 0 1 0" (str (mat3x2)) (str mx_u))
(assert-eq "no change and a matrix is that matrix" (str mx_t) (str (mat3x2-mul mx_u mx_t)))
(assert-eq "a matrix and no change is that matrix" (str mx_t) (str (mat3x2-mul mx_t mx_u)))
(assert-eq "no change undone is no change" (str mx_u) (str (mat3x2-invert mx_u)))
(assert-eq "a point is where it was" "(3.00000 4.00000)" (str (mat3x2-point mx_u 3 4)))
(defq mx_b (list 1.0 2.0 3.0 4.0))
(assert-eq "a box is the same box" (str mx_b) (str (mat3x2-box mx_b mx_u)))
(assert-error ":nil is not a matrix" (mat3x2-mul :nil mx_t) {(mat3x2-mul ma mb [out]) wrong_types})

;each kind
(assert-eq "with nothing given it is 1 0 0 0 1 0" "(1.00000 0.00000 0.00000 0.00000 1.00000 0.00000)" (str (mat3x2)))
(assert-eq "moved" "(13.00000 24.00000)" (str (mat3x2-point mx_t 3 4)))
(assert-eq "scaled about a point" "(5.00000 7.00000)" (str (mat3x2-point (mat3x2-scale 2 3 1 1) 3 3)))
(assert-true "a quarter turn is from x to y" (mx-near? (mat3x2-point (mat3x2-rot +fp_hpi) 1 0) (list 0.0 1.0)))
(assert-true "about a point" (mx-near? (mat3x2-point (mat3x2-rot +fp_hpi 10 10) 20 10) (list 10.0 20.0)))
;a skew leans one way along the other, svg's skewX and skewY: a point
;keeps its height and moves across by tan of the angle for each of it
(assert-true "an eighth of a skew along x moves a point across by its height" (mx-near? (mat3x2-point (mat3x2-skew (/ +fp_pi 4.0)) 2 3) (list 5.0 3.0)))
(assert-true "and along y up by how far across it is" (mx-near? (mat3x2-point (mat3x2-skew 0.0 (/ +fp_pi 4.0)) 2 3) (list 2.0 5.0)))
(assert-true "a skew of nothing is no change" (mx-near? (mat3x2-skew 0.0) (mat3x2)))
;the native multiply of :path, (mat3x2-mul), what (mat3x2-mul) uses: the
;one on the right first, and the one it gives can be either it was given
(assert-eq "the one on the right first" "(12.00000 7.00000)" (str (mat3x2-point (mat3x2-mul (mat3x2-translate 10 5) (mat3x2-scale 2)) 1 1)))
(defq mx_a (mat3x2 1.5 -0.25 7.0 0.5 2.0 -3.0) mx_b (mat3x2 0.75 0.5 -2.0 -0.5 1.25 4.0)
	mx_ab (str (mat3x2-mul mx_a mx_b)) mx_l (cat mx_a) mx_r (cat mx_b))
(assert-eq "it can be given back as the one on the left" mx_ab (str (mat3x2-mul mx_l mx_b mx_l)))
(assert-eq "or as the one on the right" mx_ab (str (mat3x2-mul mx_a mx_r mx_r)))
(assert-eq "a path of points is moved by the same matrix" "(12.00000 7.00000 14.00000 9.00000)"
	(str (mat3x2-vec2-mul (mat3x2-mul (mat3x2-translate 10 5) (mat3x2-scale 2)) (path 1.0 1.0 2.0 2.0) (path 0.0 0.0 0.0 0.0))))
(assert-eq "mul does the second given first" "(26.00000 48.00000)"
	(str (mat3x2-point (mat3x2-mul (mat3x2-scale 2) mx_t) 3 4)))
(defq mx_m (mat3x2-mul (mat3x2-rot 0.7 3 4) (mat3x2-scale 2.5 0.5 1 1)))
(assert-true "invert undoes it" (mx-near? (apply (const mat3x2-point)
			(cat (list (mat3x2-invert mx_m)) (mat3x2-point mx_m 7 9))) (list 7.0 9.0)))
(assert-eq "one that flattens has none, no change is given" (str (mat3x2)) (str (mat3x2-invert (mat3x2 1.0 1.0 0.0 1.0 1.0 0.0))))
(assert-true "the box round a box turned an eighth" (mx-near?
		(mat3x2-box (list -1.0 -1.0 1.0 1.0) (mat3x2-rot (/ +fp_pi 4.0))) (list -1.4142 -1.4142 1.4142 1.4142)))

;boxes
(assert-eq "join" "(0.00000 1.00000 9.00000 8.00000)" (str (vec-box-join-2d (list 0.0 2.0 5.0 8.0) (list 3.0 1.0 9.0 4.0))))
(assert-true "join with :nil is the other" (eql (vec-box-join-2d :nil mx_b) mx_b))
(assert-true "two that overlap" (vec-collide-boxes-2d (list 0.0 0.0 5.0 5.0) (list 4.0 4.0 9.0 9.0)))
(assert-true "two that only share a side do not" (not (vec-collide-boxes-2d (list 0.0 0.0 5.0 5.0) (list 5.0 0.0 9.0 5.0))))
(assert-true "nor does one and :nil" (not (vec-collide-boxes-2d mx_b :nil)))

;a line against a box
(assert-true "inside it" (vec-collide-line-box-2d 2.0 2.0 3.0 3.0 0.0 0.0 10.0 10.0))
(assert-true "across it" (vec-collide-line-box-2d -5.0 5.0 15.0 5.0 0.0 0.0 10.0 10.0))
(assert-true "ends in it" (vec-collide-line-box-2d -5.0 -5.0 1.0 1.0 0.0 0.0 10.0 10.0))
(assert-true "past its corner" (not (vec-collide-line-box-2d -5.0 3.0 3.0 -5.0 0.0 0.0 10.0 10.0)))
(assert-true "beside it" (not (vec-collide-line-box-2d 11.0 0.0 11.0 10.0 0.0 0.0 10.0 10.0)))

;the nearest point of a line
(assert-eq "part way" "(5.00000 0.00000 0.50000)" (str (vec-nearest-on-line-2d 5.0 3.0 0.0 0.0 10.0 0.0)))
(assert-eq "before its start" "(0.00000 0.00000 0.00000)" (str (vec-nearest-on-line-2d -4.0 3.0 0.0 0.0 10.0 0.0)))
(assert-eq "past its end" "(10.00000 0.00000 1.00000)" (str (vec-nearest-on-line-2d 14.0 3.0 0.0 0.0 10.0 0.0)))
(assert-eq "a line of no length" "(2.00000 2.00000 0.00000)" (str (vec-nearest-on-line-2d 4.0 3.0 2.0 2.0 2.0 2.0)))

;angles
(assert-true "three half turns is one the other way" (mx-near? (list (vec-angle-wrap (* 3.0 +fp_hpi))) (list (neg +fp_hpi))))
(assert-eq "pi stays" (str +fp_pi) (str (vec-angle-wrap +fp_pi)))
;minus pi wraps by a whole turn, +fp_2pi, each the fixed nearest its own
;value, so the two are not one twice the other and it lands within a step
(assert-true "minus pi is pi" (mx-near? (list (vec-angle-wrap (neg +fp_pi))) (list +fp_pi)))

;the 3x4 matrix of a flat thing in space, its multiply native, (mat3x4-mul):
;a place by a place is the one place, a turn then a shift; the no change
;matrix either side the other; out either of the two; and what it refuses
(defq mx_p (mat3x4-place 1.0 2.0 3.0 0.3 0.2 0.1 1.5 1.5 0.5 0.5)
	mx_i (fixeds 1.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 1.0 0.0))
(assert-eq "no change and a place is that place" (str mx_p) (str (mat3x4-mul mx_i mx_p)))
(assert-eq "a place and no change is that place" (str mx_p) (str (mat3x4-mul mx_p mx_i)))
(defq mx_q (mat3x4-place 4.0 5.0 6.0 0.0 0.0 0.0 1.0 1.0 0.0 0.0))
(assert-eq "a shift after a place shifts it" (str (fixeds (elem-get mx_p 3) (elem-get mx_p 7) (elem-get mx_p 11)))
	(str (fixeds (- (elem-get (mat3x4-mul mx_q mx_p) 3) 4.0) (- (elem-get (mat3x4-mul mx_q mx_p) 7) 5.0)
		(- (elem-get (mat3x4-mul mx_q mx_p) 11) 6.0))))
(defq mx_r (mat3x4-mul mx_q mx_p) mx_a (cat mx_q) mx_b (cat mx_p))
(mat3x4-mul mx_a mx_p mx_a)
(mat3x4-mul mx_q mx_b mx_b)
(assert-eq "out the first" (str mx_r) (str mx_a))
(assert-eq "out the second" (str mx_r) (str mx_b))
(assert-error "a 3x2 is not a 3x4" (mat3x4-mul mx_t mx_p) {(mat3x4-mul ma mb [out]) wrong_types})
(assert-error "nor an out too short" (mat3x4-mul mx_p mx_p (fixeds 1.0)) {(mat3x4-mul ma mb [out]) wrong_types})
(undef (env) 'mx_p 'mx_i 'mx_q 'mx_r 'mx_a 'mx_b)
