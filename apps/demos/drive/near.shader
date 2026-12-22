;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The cars' sun maps, functions for a pixel shader to import, after
; lib/gpu/shaders/sun.shader: two maps, small, of the cars alone, near
; the eye, drawn each frame as they move, car_sun.shader, so their shade
; is as sharp as they are and goes with them. The near map, wide, of all
; the cars near enough to be seen sharp, and the fine one, a small box of
; it round the car nearest the eye, many times finer, where a
; light car's paint shows the steps of the near one's pixels as its
; shade's edge, ragged and crawling as the cars move through them. Read
; as the sun's map is, four pixels round a place, sun_map.shader; the
; fine map where a place is in its box, the near one
; past it, eased from one to the other over the box's edge, (cars-reach).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_map.shader" near)
(import "lib/gpu/shaders/sun_map.shader" fine)

;how much of the sun the cars leave a face at a place, facing the way to
;the sun at it, of the near map: at is where it is in the map's view,
;(sun-lens), texels how many pixels the map is across, bias as
;(sun-reach). A place off the map is in the sun, and so is one past the
;far end of its depth, further from the sun than any car in it reaches
;its shade, or the end of the map's box, moving with the eye, would
;slide as a shade across all there, a bridge, a stand
(defun near-reach :float (:vec3 at facing way :float texels bias)
	(defq inside (map-in at))
	(if (<= inside 0.0) (return 1.0))
	(mix 1.0 (near-four at texels (- (:z at) (sun-slant facing way bias))) inside))

;how much of the sun the cars leave a face at a place, if the maps are
;on: the fine map's, fine_place where it is in that map's view, ftexels
;its pixels across and fbias its bias, where it is in the fine map's
;box, the near map's, (near-reach), where it is not, and the two eased
;over the last tenth of the box, so its edge is not seen as a line
(defun cars-reach :float (:vec3 at fine_place facing way :float on texels bias ftexels fbias)
	(if (<= on 0.0) (return 1.0))
	(defq inside (map-in fine_place) seen 1.0)
	(if (> inside 0.0) (setq seen (fine-four fine_place ftexels (- (:z fine_place) (sun-slant facing way fbias)))))
	(if (>= inside 1.0) (return seen))
	(mix (near-reach at facing way texels bias) seen inside))
