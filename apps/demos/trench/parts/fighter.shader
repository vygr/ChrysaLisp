;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a fighter of the station's, a field in the cube -1 to 1, its
; nose to minus z, made a mesh by lib/mesh/field.inc. Of our own design: a
; core, a thick ring of a wing round it facing ahead, three stout struts
; from the one to the other, bold enough to be seen from far off, and over its nose its one eye, where the turrets'
; shader draws a sensor's red.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sdf.shader")

(defconst core_r 0.42 ring_r 0.78 ring_tube 0.15 ring_deep 0.3 strut_r 0.12
	eye_at (vec3 0.0 0.3 -0.3) eye_r 0.12 blend 0.05)

(defun field :float (:vec3 p)
	(defq core (- (length (* p (vec3 1.0 1.0 0.8))) core_r)
		;the ring, a flattened tube round the z axis
		ring (- (length (vec2 (- (length (:xy p)) ring_r) (* (:z p) (/ ring_tube ring_deep)))) ring_tube)
		;three struts, at a third of a turn each
		s1 (- (segment p (vec3 0.0 0.0 0.0) (vec3 0.0 ring_r 0.0)) strut_r)
		s2 (- (segment p (vec3 0.0 0.0 0.0) (vec3 (* ring_r 0.866) (* ring_r -0.5) 0.0)) strut_r)
		s3 (- (segment p (vec3 0.0 0.0 0.0) (vec3 (* ring_r -0.866) (* ring_r -0.5) 0.0)) strut_r)
		eye (- (length (- p eye_at)) eye_r))
	(min (smin (smin core (min s1 (min s2 s3)) blend) eye blend) ring))
