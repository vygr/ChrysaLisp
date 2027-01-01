;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A corner drawn into a map of the shade, lib/gpu/shadows.inc, for a
; vertex shader to import, its input cast_lens the light's view:
;
;	(defvarying :float cast_depth)
;	...
;	(defq at (shadow-at place))
;	(setq cast_depth (:z at))
;	(shadow-cast at)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 cast_lens)

;where a place of the world is in the light's view
(defun shadow-at :vec4 (:vec3 place)
	(* cast_lens (vec4 place 1.0)))

;where it is drawn on the map: what is nearer the light than the map is
;laid on its near face, a hundredth in, for just on it the GPU draws
;none, so it still shades all of the map however far off it is
(defun shadow-cast :vec4 (:vec4 at)
	(vec4 (:x at) (:y at) (max (:z at) 0.01) (:w at)))
