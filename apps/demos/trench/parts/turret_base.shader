;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, a wall turret's base, a field in the cube -1 to 1, the wall at
; minus y, made a mesh by lib/mesh/field.inc: a plate on the wall, a
; squat dome out of it, and a collar the head turns in.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sdf.shader")

(defconst plate_y -0.88 plate_half 0.92 plate_thick 0.1 dome_y -0.75 dome_r 0.62
	collar_y -0.18 collar_r 0.4 collar_thick 0.07 blend 0.06)

(defun field :float (:vec3 p)
	(defq plate (box (- p (vec3 0.0 plate_y 0.0)) (vec3 plate_half plate_thick plate_half))
		dome (max (- (length (- p (vec3 0.0 dome_y 0.0))) dome_r) (- plate_y (:y p)))
		collar (max (- (length (:xz p)) collar_r) (- (abs (- (:y p) collar_y)) collar_thick)))
	(smin (smin plate dome blend) collar blend))
