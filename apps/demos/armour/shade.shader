;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the shade of the light, sun's or moon's, for a pixel shader to
; import: two maps of it, lib/gpu/sun.inc, the wide one of all the city
; round the walker, the sun's own, lib/gpu/shaders/sun.shader, and the
; near one, much finer, of what is near, where the blocks' kits are, so
; a sill's shade, a balcony's, an awning's, is as sharp as they are.
; Where a place is on the near map it is that map's, eased to the wide
; one's over the last tenth of the near map to its edge.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun.shader")

(deftexture near_map)

;1 if nothing nearer the light than d is at pixel i of the near map,
;texels across, else 0
(defun near-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture near_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;how much of the light reaches a face at a place, 1 all to 0 none, facing
;the way to the light: sun_at where it is in the wide map's view, near_at
;in the near's, each map's pixels across and bias, (sun-reach); none if
;the maps are off
(defun shade :float (:vec3 sun_at near_at facing way :float on texels bias ntexels nbias)
	(if (<= on 0.0) (return 1.0))
	(defq wide (sun-seen sun_at texels (sun-slant facing way bias))
		u (+ 0.5 (* 0.5 (:x near_at))) v (- 0.5 (* 0.5 (:y near_at)))
		in (* 10.0 (min (min u (- 1.0 u)) (min v (- 1.0 v)))))
	(if (or (<= in 0.0) (> (:z near_at) 1.0)) (return wide))
	(defq d (- (:z near_at) (sun-slant facing way nbias)) x (- (* u ntexels) 0.5) y (- (* v ntexels) 0.5)
		i (floor x) j (floor y) fx (- x i) fy (- y j)
		near (mix (mix (near-open (vec2 i j) ntexels d) (near-open (vec2 (+ i 1.0) j) ntexels d) fx)
			(mix (near-open (vec2 i (+ j 1.0)) ntexels d) (near-open (vec2 (+ i 1.0) (+ j 1.0)) ntexels d) fx) fy))
	(mix wide near (clamp in 0.0 1.0)))
