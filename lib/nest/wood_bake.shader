;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the sheet of a wood's grain, a pixel shader for
; ./bake_sheets.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture. It is +vox_wood_big voxels across, its grain runs up it, and it
; goes on into itself every way. How dark a place is by the rings the tree
; grew by in the red, by its pores, short and thin, in the green, and how
; light its board is about there in the blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

;how many rings there are across the sheet, how far they wander, in rings,
;and once round, radians
(defconst rings 16.0 wander 3.0 once "6.2831853")

;noise so many across and so many up, going round
(defun streaks :float (:vec2 at size)
	(round-noise (* at size) size))

(defun main :vec4 (:vec2 frag)
	(defq at (* (+ screen 1.0) 0.5)
		bow (+ (* 0.7 (streaks at (vec2 3.0 2.0))) (* 0.3 (streaks at (vec2 9.0 4.0))))
		wave (+ 0.5 (* 0.5 (cos (* once (+ (* rings (:x at)) (* wander bow))))))
		fine (streaks at (vec2 160.0 6.0)) pore (streaks at (vec2 256.0 20.0)))
	;a ring comes on slowly and ends at once, so it is dark on a thin line
	(vec4 (clamp (* (pow wave 3.0) (+ 0.6 (* 0.6 fine))) 0.0 1.0)
		(ease 0.7 0.95 pore)
		(clamp (+ 0.25 (* 0.3 fine) (* 0.45 (streaks at (vec2 6.0 1.0)))) 0.0 1.0) 1.0))
