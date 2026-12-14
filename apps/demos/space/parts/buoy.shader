;a marker buoy: a round float, a fender ring round its middle, a mast up
;from it and a lamp on top, run together, upright along y
(import "lib/gpu/shaders/sdf.shader")
(defconst drop 0.3 float_r 0.42 ring_r 0.08 mast 0.06 mast_mid 0.35 mast_half 0.3 lamp_at 0.72 lamp 0.16
	ring_blend 0.06 mast_blend 0.08)
(defun field :float (:vec3 p)
	(defq r (length (vec2 (:x p) (:z p))) y (+ (:y p) drop)
		body (- (length (vec3 (:x p) y (:z p))) float_r)
		ring (- (length (vec2 (- r 0.5) y)) ring_r)
		pole (max (- r mast) (- (abs (- (:y p) mast_mid)) mast_half))
		light (- (length (- p (vec3 0.0 lamp_at 0.0))) lamp))
	(smin (smin (smin body ring ring_blend) pole mast_blend) light 0.05))
