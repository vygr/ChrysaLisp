;a missile: a round body along y, a pointed nose up, and four fins at its
;tail, run together
(import "lib/gpu/shaders/sdf.shader")
(defconst radius 0.16 half 0.55 nose_at 0.35 nose_long 0.55 nose_r2 0.0256 tail_at 0.6 tail_half 0.16
	fin_span 0.4 fin_blend 0.03)
(defun field :float (:vec3 p)
	(defq x (:x p) y (:y p) z (:z p) r (length (vec2 x z))
		body (max (- r radius) (- (abs (+ y 0.2)) half))
		ny (/ (- y nose_at) nose_long)
		nose (* (- (sqrt (+ (/ (* r r) nose_r2) (* ny ny))) 1.0) radius)
		tail (- (abs (+ y tail_at)) tail_half)
		fins (min (max (max (- (abs x) 0.05) (- (abs z) fin_span)) tail)
			(max (max (- (abs z) 0.05) (- (abs x) fin_span)) tail)))
	(smin (smin body nose 0.05) fins fin_blend))
