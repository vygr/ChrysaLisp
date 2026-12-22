;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sun's map, functions for a pixel shader to import, lib/gpu/sun.inc:
; how much of the sun reaches a place, by whether anything nearer the sun
; is there, as the map has it. The map is drawn from the sun, all one way,
; each pixel of it how far what is nearest the sun there is, and drawn by
; sun_depth.shader, which packs that in its red and green, 1 less it, so
; a pixel nothing was drawn on, cleared to 0, is as far as can be.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sun_map.shader" sun)

;how much of the sun reaches a place, 1 all of it to 0 none: at is
;where it is in the sun's view, (sun-lens), worked out by the vertex
;shader, ./sun_place.shader, a varying, the view straight so it is
;right between vertices, texels how many pixels the map is across, and
;bias how much nearer the sun a place may be found than it is, so a
;face is not in its own shade, (sun-seen). A place off the map is in
;the sun
(defun sun-lit :float (:vec3 at :float texels bias)
	(defq u (+ 0.5 (* 0.5 (:x at))) v (- 0.5 (* 0.5 (:y at))))
	(if (or (< u 0.0) (> u 1.0)) (return 1.0))
	(if (or (< v 0.0) (> v 1.0)) (return 1.0))
	(sun-edge (sun-seen at texels (- (:z at) bias)) u v))

;how much of the sun reaches a face at a place, facing the way to the sun
;at it, (sun-lit), if the map is on, its bias as it slants, (sun-slant)
(defun sun-reach :float (:vec3 at facing way :float on texels bias)
	(if (<= on 0.0) (return 1.0))
	(sun-lit at texels (sun-slant facing way bias)))
