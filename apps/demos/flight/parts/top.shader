;two cones point to point, a band round where they meet, and a knob
(import "apps/demos/flight/parts/craft.shader")
(defconst slope 1.25 cone 0.82 cone_scale 0.62 band_at 0.8 knob_at 0.64 knob 0.09)
(defun field :float (:vec3 p)
	(defq r (length (vec2 (:x p) (:z p))))
	(smin (smin (* (- (+ r (* (abs (:y p)) slope)) cone) cone_scale)
			(- (length (vec2 (- r band_at) (:y p))) 0.05) 0.05)
		(- (length (- p (vec3 0.0 knob_at 0.0))) knob) 0.05))
