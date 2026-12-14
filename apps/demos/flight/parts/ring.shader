;a ring, thick in eight places round it, blobs, with the rim of what it is
;round seen between them
(import "apps/demos/flight/parts/craft.shader")
(defconst at 0.86 thin 0.04 lobe 0.08)
(defun field :float (:vec3 p)
	(defq l (max 0.0 (lobes8 (:x p) (:z p))))
	(- (length (vec2 (- (length (vec2 (:x p) (:z p))) at) (:y p))) (+ thin (* lobe l l))))
