;the bell of a jellyfish, a shell of a dome, its hem in eight waves
(import "apps/demos/flight/parts/craft.shader")
(defconst squash 0.85 at 0.72 thick 0.07)
(defun field :float (:vec3 p)
	(max (- (abs (- (length (vec3 (:x p) (/ (:y p) squash) (:z p))) at)) thick)
		(neg (+ (:y p) 0.1 (* 0.05 (lobes8 (:x p) (:z p)))))))
