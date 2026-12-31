(report-header "Matrix: the 3x2 of the plane, boxes, lines against them")

(import "lib/math/matrix.inc")
(import "lib/consts/numbers.inc")

(defun mx-near? (a b) (every (# (< (abs (- %0 %1)) 0.001)) a b))

;+mat3x2_unity is the matrix of no change, held once, and a matrix is
;always given, :nil is not one
(defq mx_t (mat3x2-translate 10 20) mx_u +mat3x2_unity mx_b (list 1.0 2.0 3.0 4.0))
(assert-list-eq "no change on either side of a matrix, undone, and of a box, is no change" (list mx_t mx_t mx_u mx_b)
	(list (mat3x2-mul mx_u mx_t) (mat3x2-mul mx_t mx_u) (mat3x2-invert mx_u) (mat3x2-box mx_b mx_u)))
(assert-error ":nil is not a matrix" (mat3x2-mul :nil mx_t) {(mat3x2-mul ma mb [out]) wrong_types})

;each kind
(assert-eq "with nothing given it is 1 0 0 0 1 0" "(1.00000 0.00000 0.00000 0.00000 1.00000 0.00000)" (str (mat3x2)))
(assert-eq "scaled about a point" "(5.00000 7.00000)" (str (mat3x2-point (mat3x2-scale 2 3 1 1) 3 3)))
(assert-list-eq "a quarter turn is from x to y, about a point" '(:t :t) (list
	(if (mx-near? (mat3x2-point (mat3x2-rot +fp_hpi) 1 0) (list 0.0 1.0)) :t)
	(if (mx-near? (mat3x2-point (mat3x2-rot +fp_hpi 10 10) 20 10) (list 10.0 20.0)) :t)))
;a skew leans one way along the other, svg's skewX and skewY: a point
;keeps its height and moves across by tan of the angle for each of it
(assert-list-eq "an eighth of a skew along x moves a point across by its height, and along y up by how far across it is" '(:t :t) (list
	(if (mx-near? (mat3x2-point (mat3x2-skew (/ +fp_pi 4.0)) 2 3) (list 5.0 3.0)) :t)
	(if (mx-near? (mat3x2-point (mat3x2-skew 0.0 (/ +fp_pi 4.0)) 2 3) (list 2.0 5.0)) :t)))
;the native multiply of :path, (mat3x2-mul), what (mat3x2-mul) uses: the
;one on the right first, and the one it gives can be either it was given
(assert-eq "the one on the right first" "(12.00000 7.00000)" (str (mat3x2-point (mat3x2-mul (mat3x2-translate 10 5) (mat3x2-scale 2)) 1 1)))
(defq mx_a (mat3x2 1.5 -0.25 7.0 0.5 2.0 -3.0) mx_b (mat3x2 0.75 0.5 -2.0 -0.5 1.25 4.0)
	mx_ab (str (mat3x2-mul mx_a mx_b)) mx_l (cat mx_a) mx_r (cat mx_b))
(assert-list-eq "it can be given back as the one on the left, or as the one on the right" (list mx_ab mx_ab) (list
	(str (mat3x2-mul mx_l mx_b mx_l))
	(str (mat3x2-mul mx_a mx_r mx_r))))
(assert-eq "a path of points is moved by the same matrix" "(12.00000 7.00000 14.00000 9.00000)"
	(str (mat3x2-vec2-mul (mat3x2-mul (mat3x2-translate 10 5) (mat3x2-scale 2)) (path 1.0 1.0 2.0 2.0) (path 0.0 0.0 0.0 0.0))))
(defq mx_m (mat3x2-mul (mat3x2-rot 0.7 3 4) (mat3x2-scale 2.5 0.5 1 1)))
(assert-true "invert undoes it" (mx-near? (apply (const mat3x2-point)
			(cat (list (mat3x2-invert mx_m)) (mat3x2-point mx_m 7 9))) (list 7.0 9.0)))
(assert-eq "one that flattens has none, no change is given" (str (mat3x2)) (str (mat3x2-invert (mat3x2 1.0 1.0 0.0 1.0 1.0 0.0))))
(assert-true "the box round a box turned an eighth" (mx-near?
		(mat3x2-box (list -1.0 -1.0 1.0 1.0) (mat3x2-rot (/ +fp_pi 4.0))) (list -1.4142 -1.4142 1.4142 1.4142)))

;the 3x4 matrix of a flat thing in space, its multiply native, (mat3x4-mul):
;a place by a place is the one place, a turn then a shift; the no change
;matrix either side the other; out either of the two; and what it refuses
(defq mx_p (mat3x4-place 1.0 2.0 3.0 0.3 0.2 0.1 1.5 1.5 0.5 0.5)
	mx_i (fixeds 1.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 1.0 0.0))
(assert-list-eq "no change and a place is that place, a place and no change is that place" (list (str mx_p) (str mx_p)) (list
	(str (mat3x4-mul mx_i mx_p))
	(str (mat3x4-mul mx_p mx_i))))
(defq mx_q (mat3x4-place 4.0 5.0 6.0 0.0 0.0 0.0 1.0 1.0 0.0 0.0))
(assert-eq "a shift after a place shifts it" (str (fixeds (elem-get mx_p 3) (elem-get mx_p 7) (elem-get mx_p 11)))
	(str (fixeds (- (elem-get (mat3x4-mul mx_q mx_p) 3) 4.0) (- (elem-get (mat3x4-mul mx_q mx_p) 7) 5.0)
		(- (elem-get (mat3x4-mul mx_q mx_p) 11) 6.0))))
(defq mx_r (mat3x4-mul mx_q mx_p) mx_a (cat mx_q) mx_b (cat mx_p))
(mat3x4-mul mx_a mx_p mx_a)
(mat3x4-mul mx_q mx_b mx_b)
(assert-list-eq "out the first, out the second" (list (str mx_r) (str mx_r)) (list
	(str mx_a)
	(str mx_b)))
(assert-error "a 3x2 is not a 3x4" (mat3x4-mul mx_t mx_p) {(mat3x4-mul ma mb [out]) wrong_types})
(assert-error "nor an out too short" (mat3x4-mul mx_p mx_p (fixeds 1.0)) {(mat3x4-mul ma mb [out]) wrong_types})
(undef (env) 'mx_p 'mx_i 'mx_q 'mx_r 'mx_a 'mx_b)

;the 4x4: a quarter turn about each way of the world, and a run of vectors
;moved, whole vectors, and an out as long
(defq mx_x (doubles +double_1 +double_0 +double_0) mx_y (doubles +double_0 +double_1 +double_0) mx_z (doubles +double_0 +double_0 +double_1)
	mx_tiny (const (/ +double_1 (n2d 1000000))) mx_v (doubles +double_2 +double_-1 +double_3 +double_1)
	mx_move (mat4x4-translate +double_1 +double_2 +double_3))
(assert-list-eq "a quarter turn about x takes y to z, about y z to x, and about z x to y" '(:t :t :t)
	(map (lambda (turn from to) (< (vec-dist (mat4x4-vec3-mul (turn +double_hpi) from) to) mx_tiny))
		(list mat4x4-rotx mat4x4-roty mat4x4-rotz) (list mx_y mx_z mx_x) (list mx_z mx_x mx_y)))
(assert-list-eq "a buffer of two vec4s, into an out" (doubles +double_3 +double_1 +double_6 +double_1 +double_3 +double_1 +double_6 +double_1)
	(mat4x4-vec4-mul mx_move (cat mx_v mx_v) (cat mx_v mx_v)))
(assert-true "and of two vec3s, turned" (< (vec-dist (doubles +double_0 +double_1 +double_0 +double_-1 +double_0 +double_0)
		(mat4x4-vec3-mul (mat4x4-rotz +double_hpi) (cat mx_x mx_y) (cat mx_x mx_y))) mx_tiny))
(assert-error "vec4s and a half" (mat4x4-vec4-mul mx_move (cat mx_v mx_x)) {(mat4x4-v4-mul ma v [out]) wrong_types})
(assert-error "vec4s into short" (mat4x4-vec4-mul mx_move (cat mx_v mx_v) (cat mx_v)) {(mat4x4-v4-mul ma v [out]) wrong_types})
(assert-error "vec3s and a third" (mat4x4-vec3-mul mx_move mx_v) {(mat4x4-v3-mul ma v [out]) wrong_types})
(assert-error "vec3s into short" (mat4x4-vec3-mul mx_move (cat mx_x mx_y) (cat mx_x)) {(mat4x4-v3-mul ma v [out]) wrong_types})
