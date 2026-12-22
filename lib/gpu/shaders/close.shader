;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A close map of the sun, functions for a pixel shader to import, after
; lib/gpu/shaders/sun.shader: a second map, finer, of what is round the
; eye, drawn each frame as it moves, its middle a pixel of it at a time,
; (sun-lens) of lib/gpu/sun.inc, so the shade of what is still stays
; still on it. Where a place is on it, it is read in the wide map's
; stead, as the wide map is, (sun-lit), eased to the wide map over its
; last tenth, (close-reach).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sun_map.shader" close)

;how much of the sun reaches a face at a place, 1 all to 0 none, facing
;the way to the sun at it: at where it is in the wide map's view,
;close_at in the close map's, each map's pixels across and bias, its
;bias more as the face slants, (sun-slant); the close map's where it is
;on it, eased to the wide map's, (sun-lit), over its edge, the wide map
;not read where it is not seen; ctexels 0 the wide map's alone; none if
;the maps are off
(defun close-reach :float (:vec3 at close_at facing way :float on texels bias ctexels cbias)
	(if (<= on 0.0) (return 1.0))
	(defq in_c 0.0 lit 1.0 close 1.0)
	(if (> ctexels 0.0) (setq in_c (map-in close_at)))
	(if (> in_c 0.0) (setq close (close-seen close_at ctexels (- (:z close_at) (sun-slant facing way cbias)))))
	(if (>= in_c 1.0) (return close))
	(setq lit (sun-lit at texels (sun-slant facing way bias)))
	(if (> in_c 0.0) (setq lit (mix lit close in_c)))
	lit)
