;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the shade of the light, sun's or moon's, for a pixel shader to
; import: three maps of it, lib/gpu/sun.inc, the wide one of all the city
; round the walker, the sun's own, lib/gpu/shaders/sun.shader, the near
; one, finer, of what is near, where the near objects are, so a sill's
; shade, a balcony's, an awning's, is as sharp as they are, and the close
; one, finer again, of what is round the walker, so the shade in a
; window's reveal a few cm deep is, lib/gpu/shaders/close.shader. Where a
; place is on a finer map it is that map's, eased to the coarser one's
; over the last tenth of it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/close.shader")
(import "lib/gpu/shaders/sun_map.shader" near)

;how much of the light reaches a place, 1 all to 0 none: sun_at where it
;is in the wide map's view, near_at in the near's, close_at in the close
;one's, each map's pixels across and bias, how much nearer the light it
;may be found, the maps of the faces turned from it only, so a face lit
;is never in its own shade; none if the maps are off. Each finer map's, eased to
;the coarser's at its edge, the coarser not read where it is not seen
(defun shade :float (:vec3 sun_at near_at close_at :float on texels bias ntexels nbias ctexels cbias)
	(if (<= on 0.0) (return 1.0))
	(defq in_c (map-in close_at) in_n (map-in near_at) lit 1.0)
	(if (>= in_c 1.0) (return (close-seen close_at ctexels (- (:z close_at) cbias))))
	(if (< in_n 1.0) (setq lit (sun-lit sun_at texels bias)))
	(if (> in_n 0.0) (setq lit (mix lit (near-seen near_at ntexels (- (:z near_at) nbias)) in_n)))
	(if (> in_c 0.0) (setq lit (mix lit (close-seen close_at ctexels (- (:z close_at) cbias)) in_c)))
	lit)
