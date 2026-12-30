;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Distance fields and noise, functions for a shader to import,
; (import "lib/gpu/shaders/sdf.shader"). A field gives how far a
; point is from the surface of a shape, less than 0 inside it, as a
; raymarch steps by. No inputs, no main, as any imported file.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a number from 0 to 1 that looks random, of a number
(defun hash :float (:float n)
	(fract (* (sin n) 43758.5453)))

;three of them, of a point
(defun hash33 :vec3 (:vec3 p)
	(defq n (sin (dot p (vec3 7 157 113))))
	(fract (* (vec3 2097152 262144 32768) n)))

;value noise, smooth from 0 to 1 across space
(defun noise :float (:vec3 x)
	(defq p (floor x) f (fract x))
	(setq f (* f f (- 3.0 (* 2.0 f))))
	(defq n (+ (* (:x p) 7.0) (* (:y p) 57.0) (* 111.0 (:z p))))
	(mix
		(mix (mix (hash (+ n 0.0)) (hash (+ n 7.0)) (:x f))
			(mix (hash (+ n 57.0)) (hash (+ n 64.0)) (:x f)) (:y f))
		(mix (mix (hash (+ n 111.0)) (hash (+ n 118.0)) (:x f))
			(mix (hash (+ n 168.0)) (hash (+ n 175.0)) (:x f)) (:y f))
		(:z f)))

;field equation for a sphere
(defun sphere :float (:vec3 p center :float radius)
	(- (length (- p center)) radius))

;field equation for a cube
(defun box :float (:vec3 p b)
	(defq d (- (abs p) b))
	(+ (min (max (:x d) (max (:y d) (:z d))) 0.0) (length (max d 0.0))))

;field equation for a rounded cube
(defun rounded_cube :float (:vec3 p xt :float r)
	(- (length (max (+ (- (abs p) xt) (vec3 r)) 0.0)) r))

;field equation for an ellipsoid, r its three radii: near enough outside it for a
;ray to step by, and in it never more than it is
(defun ellipsoid :float (:vec3 p r)
	(defq near (length (/ p r)))
	(if (< near 1.0) (* (- near 1.0) (min (:x r) (min (:y r) (:z r)))) (/ (* near (- near 1.0)) (length (/ p (* r r))))))

;field equation for a rod stood on y, high half how high it is
(defun rod :float (:vec3 p :float radius high)
	(defq d (vec2 (- (length (:xz p)) radius) (- (abs (:y p)) high)))
	(+ (min (max (:x d) (:y d)) 0.0) (length (max d 0.0))))

;field equation for a cone stood on y, high half how high it is, of such a radius
;at the foot and at the top
(defun stood_cone :float (:vec3 p :float foot top high)
	(defq q (vec2 (length (:xz p)) (:y p)) k (vec2 (- top foot) (* 2.0 high))
		ca (vec2 (- (:x q) (min (:x q) (if (< (:y q) 0.0) foot top))) (- (abs (:y q)) high))
		cb (+ (- q (vec2 top high)) (* k (clamp (/ (dot (- (vec2 top high) q) k) (dot k k)) 0.0 1.0))))
	(* (if (and (< (:x cb) 0.0) (< (:y ca) 0.0)) -1.0 1.0) (sqrt (min (dot ca ca) (dot cb cb)))))

;field equation for a ring laid flat
(defun flat_ring :float (:vec3 p :float radius thick)
	(- (length (vec2 (- (length (:xz p)) radius) (:y p))) thick))

;smooth min between two values
(defun smin :float (:float a b k)
	(defq h (clamp (+ 0.5 (/ (* 0.5 (- b a)) k)) 0.0 1.0))
	(- (mix b a h) (* k h (- 1.0 h))))

;how far a point is from the line from a to b
(defun segment :float (:vec3 p a b)
	(defq u (- b a) q (- p a) t (clamp (/ (dot q u) (dot u u)) 0.0 1.0))
	(length (- q (* u t))))
