;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the shade of the light, sun's or moon's, for a pixel shader to
; import: three maps of it, lib/gpu/sun.inc, the wide one of all the city
; round the walker, the sun's own, lib/gpu/shaders/sun.shader, the near
; one, finer, of what is near, where the near objects are, so a sill's
; shade, a balcony's, an awning's, is as sharp as they are, and the close
; one, finer again, of what is round the walker, so the shade in a
; window's reveal a few cm deep is. Where a place is on a finer map it is
; that map's, eased to the coarser one's over the last tenth of it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun.shader")

(deftexture near_map)
(deftexture close_map)

;1 if nothing nearer the light than d is at pixel i of the near map,
;texels across, else 0; of the close map
(defun near-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture near_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

(defun close-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture close_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;how much of the light reaches a face at a place, 1 all to 0 none, facing
;the way to the light: sun_at where it is in the wide map's view, near_at
;in the near's, each map's pixels across and bias, (sun-reach); none if
;the maps are off
;how far in a place at is on a map, 1 from a tenth of it in, falling to 0
;at its edge, 0 off it
(defun map-in :float (:vec3 at)
	(defq u (+ 0.5 (* 0.5 (:x at))) v (- 0.5 (* 0.5 (:y at))))
	(if (> (:z at) 1.0) (return 0.0))
	(clamp (* 10.0 (min (min u (- 1.0 u)) (min v (- 1.0 v)))) 0.0 1.0))

;how much nearer the light than it is a place may be found on a map, so a
;face is not in its own shade: bias, as it slants from the light, so far
;as the box read about it spans, (sun-slant), more on a face more slanted
(defun slant :float (:vec3 facing way :float bias)
	(defq ndl (max (dot facing way) 0.02) side (sqrt (max 0.0 (- 1.0 (* ndl ndl)))))
	(* bias (+ 1.0 (min 12.0 (* 2.0 (/ side ndl))))))

;a row of four pixels of the near map, from i j, how open each is, weighed
;as the edge of a box three pixels wide, (sun-row)
(defun near-row :float (:float i j texels d fx)
	(+ (* (- 1.0 fx) (near-open (vec2 i j) texels d)) (near-open (vec2 (+ i 1.0) j) texels d)
		(near-open (vec2 (+ i 2.0) j) texels d) (* fx (near-open (vec2 (+ i 3.0) j) texels d))))

;the same of the close map
(defun close-row :float (:float i j texels d fx)
	(+ (* (- 1.0 fx) (close-open (vec2 i j) texels d)) (close-open (vec2 (+ i 1.0) j) texels d)
		(close-open (vec2 (+ i 2.0) j) texels d) (* fx (close-open (vec2 (+ i 3.0) j) texels d))))

;how much of the light reaches a place at on the near map, 1 all to 0
;none, its pixels texels across, d how deep it is less its bias: as the
;wide map is read, (sun-seen), a box of three pixels about it, moved by
;the sub-frame's jitter, so its shade's edge is soft and has no steps
(defun near-seen :float (:vec3 at :float texels d)
	(defq moved (jitter) x (- (+ (* (+ 0.5 (* 0.5 (:x at))) texels) (:x moved)) 0.5)
		y (- (- (* (- 0.5 (* 0.5 (:y at))) texels) (:y moved)) 0.5)
		i (floor x) j (floor y) fx (- x i) fy (- y j) i0 (- i 1.0))
	(/ (+ (* (- 1.0 fy) (near-row i0 (- j 1.0) texels d fx)) (near-row i0 j texels d fx)
		(near-row i0 (+ j 1.0) texels d fx) (* fy (near-row i0 (+ j 2.0) texels d fx))) 9.0))

;the same of the close map
(defun close-seen :float (:vec3 at :float texels d)
	(defq moved (jitter) x (- (+ (* (+ 0.5 (* 0.5 (:x at))) texels) (:x moved)) 0.5)
		y (- (- (* (- 0.5 (* 0.5 (:y at))) texels) (:y moved)) 0.5)
		i (floor x) j (floor y) fx (- x i) fy (- y j) i0 (- i 1.0))
	(/ (+ (* (- 1.0 fy) (close-row i0 (- j 1.0) texels d fx)) (close-row i0 j texels d fx)
		(close-row i0 (+ j 1.0) texels d fx) (* fy (close-row i0 (+ j 2.0) texels d fx))) 9.0))

;how much of the light reaches a face at a place, 1 all to 0 none, facing
;the way to the light: sun_at where it is in the wide map's view, near_at
;in the near's, close_at in the close one's, each map's pixels across and
;bias, (sun-reach); none if the maps are off. Each finer map's, eased to
;the coarser's at its edge, the coarser not read where it is not seen
(defun shade :float (:vec3 sun_at near_at close_at facing way :float on texels bias ntexels nbias ctexels cbias)
	(if (<= on 0.0) (return 1.0))
	(defq in_c (map-in close_at) in_n (map-in near_at) lit 1.0)
	(if (>= in_c 1.0) (return (close-seen close_at ctexels (- (:z close_at) (slant facing way cbias)))))
	(if (< in_n 1.0) (setq lit (sun-seen sun_at texels (sun-slant facing way bias))))
	(if (> in_n 0.0) (setq lit (mix lit (near-seen near_at ntexels (- (:z near_at) (slant facing way nbias))) in_n)))
	(if (> in_c 0.0) (setq lit (mix lit (close-seen close_at ctexels (- (:z close_at) (slant facing way cbias))) in_c)))
	lit)
