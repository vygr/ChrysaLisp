;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a wall turret's head, a field in the cube -1 to 1, its guns to
; minus z, made a mesh by lib/mesh/field.inc: a ball, two barrels side by
; side and a heavier muzzle at each end, and a sensor's eye over them.
; All of it inside -0.9, a sample in from the grid's last, -0.975, or the
; mesh is cut open there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sdf.shader")

(defconst ball_r 0.46 barrel_x 0.17 barrel_from 0.0 barrel_to -0.8 barrel_r 0.065
	muzzle_from -0.68 muzzle_r 0.09 eye_y 0.3 eye_z -0.3 eye_r 0.1 blend 0.04)

(defun field :float (:vec3 p)
	(defq q (vec3 (abs (:x p)) (:y p) (:z p))
		ball (- (length p) ball_r)
		barrel (- (segment q (vec3 barrel_x 0.0 barrel_from) (vec3 barrel_x 0.0 barrel_to)) barrel_r)
		muzzle (- (segment q (vec3 barrel_x 0.0 muzzle_from) (vec3 barrel_x 0.0 barrel_to)) muzzle_r)
		eye (- (length (- p (vec3 0.0 eye_y eye_z))) eye_r))
	(min (smin (smin ball barrel blend) eye blend) muzzle))
