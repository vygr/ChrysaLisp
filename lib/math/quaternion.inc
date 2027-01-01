;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; quaternions, of doubles, w x y z: a turn about an axis held as one, no
; gimbal lock, turns made one of two by their product, and the way from
; one to another along the shortest arc, slerp. The product and the turn
; of a buffer of vec3s are natives of the doubles class, as the matrices'
; are; bound here and not in root.inc till a release
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./vector.inc")

(ffi "class/doubles/lisp_quat_mul" quat-mul)
; (quat-mul qa qb [out]) -> doubles
(ffi "class/doubles/lisp_quat_v3_rot" quat-vec3-rot)
; (quat-vec3-rot q v [out]) -> doubles
(ffi "lib/math/quat_place" quat-place)
; (quat-place insts stride p q) -> insts
;instances in a floats, stride apart, as a GPU has them, changed in
;place: each turned by q about the origin then moved by p, its place the
;first three and its turn the four from the fifth, x y z w. One of a
;thing that moves, its own kept: (quat-place (cat own) stride p q). In
;VP, lib/math/lisp.vp

;module
(env-push)

;nearer 1 than this two turns are as one, and the way between them is
;straight; less than this a way has no length
(defq +quat_close 0.9995d +quat_tiny (/ 1d 1000000d))

(defun quat-unity ()
	; (quat-unity) -> doubles
	;the turn that is none
	(doubles 1d 0d 0d 0d))

(defun quat-unit (q)
	; (quat-unit q) -> doubles
	;q made of length 1 again, as sums drift
	(nums-scale q (recip (sqrt (nums-dot q q)))))

(defun quat-axis-angle (axis angle)
	; (quat-axis-angle axis angle) -> doubles
	;a turn of angle radians about an axis, a vec3 of length 1, made of
	;length 1 itself, as sin and cos are near, not exact
	(defq h (* angle 0.5d) s (sin h))
	(bind '(x y z) axis)
	(quat-unit (doubles (cos h) (* x s) (* y s) (* z s))))

(defun quat-conj (q)
	; (quat-conj q) -> doubles
	;the turn back, of a quaternion of length 1
	(bind '(w x y z) q)
	(doubles w (neg x) (neg y) (neg z)))

(defun quat-between (a b)
	; (quat-between a b) -> doubles
	;the shortest turn that takes the way a to the way b, each a vec3 of
	;length 1; of ways opposite, a half turn about any axis across them
	(bind '(ax ay az) a)
	(bind '(bx by bz) b)
	(defq d (+ (* ax bx) (* ay by) (* az bz)))
	(cond
		((< d (neg +quat_close))
			;a half turn: an axis across a, from x, or from y if a is near x
			(defq c (if (< (abs ax) 0.5d)
					(doubles 0d az (neg ay))
					(doubles (neg az) 0d ax)))
			(defq w (nums-scale c (recip (sqrt (nums-dot c c)))))
			(bind '(wx wy wz) w)
			(doubles 0d wx wy wz))
		((quat-unit (cat (doubles (+ 1d d)) (vec-cross-3d a b))))))

(defun quat-slerp (a b t)
	; (quat-slerp a b t) -> doubles
	;the turn t of the way from a to b, 0 to 1, along the shortest arc, at
	;an even rate; of turns nearly one, straight and made of length 1
	(defq d (nums-dot a b))
	(when (< d 0d)
		(setq b (nums-scale b -1d) d (neg d)))
	(if (> d +quat_close)
		(quat-unit (vec-lerp a b t))
		(defq th (acos d) s (recip (sin th)))
		(nums-add (nums-scale a (* (sin (* (- 1d t) th)) s))
			(nums-scale b (* (sin (* t th)) s)))))

(defun quat-angle (a b)
	; (quat-angle a b) -> double
	;how far apart two turns are, radians, the shortest way
	(* 2d (acos (min 1d (abs (nums-dot a b))))))

(defun quat-toward (q b most)
	; (quat-toward q b most) -> doubles
	;q turned toward b by no more than most radians, all the way if it is
	;nearer; for a step a frame of a turn held to a rate
	(defq apart (quat-angle q b))
	(if (<= apart (max most +quat_tiny)) b
		(quat-slerp q b (/ most apart))))

(defun quat-mat4x4 (q)
	; (quat-mat4x4 q) -> doubles
	;the matrix of the turn, as lib/math/matrix.inc has them, rows, the
	;columns the turned axes
	(bind '(w x y z) q)
	(defq xx (* x x) yy (* y y) zz (* z z) xy (* x y) xz (* x z) yz (* y z) wx (* w x) wy (* w y) wz (* w z))
	(doubles (- 1d (* 2d (+ yy zz))) (* 2d (- xy wz)) (* 2d (+ xz wy)) 0d
		(* 2d (+ xy wz)) (- 1d (* 2d (+ xx zz))) (* 2d (- yz wx)) 0d
		(* 2d (- xz wy)) (* 2d (+ yz wx)) (- 1d (* 2d (+ xx yy))) 0d
		0d 0d 0d 1d))

(defun quat-model (q size x y z)
	; (quat-model q size x y z) -> doubles
	;the model matrix of a thing turned as q, so big, at x y z: what
	;(mat4x4-mul (mat4x4-translate x y z) (mat4x4-mul (quat-mat4x4 q)
	;(mat4x4-scale size size size))) is, made in one
	(bind '(w qx qy qz) q)
	(doubles (* size (- 1d (* 2d (+ (* qy qy) (* qz qz))))) (* size 2d (- (* qx qy) (* w qz)))
			(* size 2d (+ (* qx qz) (* w qy))) x
		(* size 2d (+ (* qx qy) (* w qz))) (* size (- 1d (* 2d (+ (* qx qx) (* qz qz)))))
			(* size 2d (- (* qy qz) (* w qx))) y
		(* size 2d (- (* qx qz) (* w qy))) (* size 2d (+ (* qy qz) (* w qx)))
			(* size (- 1d (* 2d (+ (* qx qx) (* qy qy))))) z
		0d 0d 0d 1d))

(defun quat-axes (q)
	; (quat-axes q) -> (x y z)
	;the three axes of the turn, the turned x, y and z, each a vec3
	(partition (quat-vec3-rot q (doubles 1d 0d 0d 0d 1d 0d
		0d 0d 1d)) 3))

(defun quat-axes-turn (x y z)
	; (quat-axes-turn x y z) -> doubles
	;the turn that takes the axes to x y and z, three vec3s square to one
	;another and of length 1, the columns of its matrix: of the largest of
	;the matrix's trace and its diagonal, so there is no way it is near
	;nothing and no point where it jumps, Shepperd's way
	(bind '(r00 r10 r20) x)
	(bind '(r01 r11 r21) y)
	(bind '(r02 r12 r22) z)
	(defq tr (+ r00 r11 r22))
	(quat-unit (cond
		((> tr 0d)
			(defq s (* 2d (sqrt (+ tr 1d))))
			(doubles (* s 0.25d) (/ (- r21 r12) s) (/ (- r02 r20) s) (/ (- r10 r01) s)))
		((and (> r00 r11) (> r00 r22))
			(defq s (* 2d (sqrt (- (+ 1d r00) r11 r22))))
			(doubles (/ (- r21 r12) s) (* s 0.25d) (/ (+ r01 r10) s) (/ (+ r02 r20) s)))
		((> r11 r22)
			(defq s (* 2d (sqrt (- (+ 1d r11) r00 r22))))
			(doubles (/ (- r02 r20) s) (/ (+ r01 r10) s) (* s 0.25d) (/ (+ r12 r21) s)))
		((defq s (* 2d (sqrt (- (+ 1d r22) r00 r11))))
			(doubles (/ (- r10 r01) s) (/ (+ r02 r20) s) (/ (+ r12 r21) s) (* s 0.25d))))))

(defun quat-frame (forward up)
	; (quat-frame forward up) -> doubles
	;the turn whose -z is forward and whose y is up, near enough, as a
	;view is held: up made square to forward, and any way across it if up
	;is along forward; the turn of the three axes, back, up and right
	(bind '(fx fy fz) forward)
	(defq up (nums-sub up (nums-scale forward (nums-dot up forward))) uu (nums-dot up up))
	(when (< uu +quat_tiny)
		;up along forward: any way across it, from x, or from y if forward
		;is near x
		(setq up (if (< (abs fx) 0.5d)
				(nums-sub (doubles 1d 0d 0d) (nums-scale forward fx))
				(nums-sub (doubles 0d 1d 0d) (nums-scale forward fy)))
			uu (nums-dot up up)))
	(setq up (nums-scale up (recip (sqrt uu))))
	;back, -forward, and right, up across back
	(defq back (nums-scale forward -1d))
	(quat-axes-turn (vec-cross-3d up back) up back))

;module
(export-symbols
	'(quat-unity quat-axis-angle quat-conj quat-unit quat-between quat-slerp
	quat-angle quat-toward quat-mat4x4 quat-model quat-axes quat-axes-turn quat-frame))
(env-pop)
