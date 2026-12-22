;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A close map of the sun, functions for a pixel shader to import, after
; lib/gpu/shaders/sun.shader: a second map, finer, of what is round the
; eye, drawn each frame as it moves, its middle a pixel of it at a time,
; (sun-lens) of lib/gpu/sun.inc, so the shade of what is still stays
; still on it. Where a place is on it, it is read in the wide map's
; stead, as the wide map is, (sun-seen), eased to the wide map over its
; last tenth, (close-reach).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture close_map)

;1 if nothing nearer the light than d is at pixel i of the close map,
;texels across, else 0
(defun close-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture close_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;a row of four pixels of the close map, from i j, how open each is,
;weighed as the edge of a box three pixels wide, (sun-row)
(defun close-row :float (:float i j texels d fx)
	(+ (* (- 1.0 fx) (close-open (vec2 i j) texels d)) (close-open (vec2 (+ i 1.0) j) texels d)
		(close-open (vec2 (+ i 2.0) j) texels d) (* fx (close-open (vec2 (+ i 3.0) j) texels d))))

;how much of the light reaches a place at on the close map, 1 all to 0
;none, its pixels texels across, d how deep it is less its bias: as the
;wide map is read, (sun-seen), a box of three pixels about it, where the
;place is, which the sub-frame's jitter has moved, so its shade's edge
;is soft and has no steps
(defun close-seen :float (:vec3 at :float texels d)
	(defq x (- (* (+ 0.5 (* 0.5 (:x at))) texels) 0.5) y (- (* (- 0.5 (* 0.5 (:y at))) texels) 0.5)
		i (floor x) j (floor y) fx (- x i) fy (- y j) i0 (- i 1.0))
	(/ (+ (* (- 1.0 fy) (close-row i0 (- j 1.0) texels d fx)) (close-row i0 j texels d fx)
		(close-row i0 (+ j 1.0) texels d fx) (* fy (close-row i0 (+ j 2.0) texels d fx))) 9.0))

;how far in a place at is on a map, 1 from a tenth of it in, falling to 0
;at its edge, 0 off it, or nearer the light than it or further
(defun map-in :float (:vec3 at)
	(defq u (+ 0.5 (* 0.5 (:x at))) v (- 0.5 (* 0.5 (:y at))))
	(if (or (< (:z at) 0.0) (> (:z at) 1.0)) (return 0.0))
	(clamp (* 10.0 (min (min u (- 1.0 u)) (min v (- 1.0 v)))) 0.0 1.0))

;how much of the sun reaches a face at a place, 1 all to 0 none, facing
;the way to the sun at it: at where it is in the wide map's view,
;close_at in the close map's, each map's pixels across and bias, its
;bias more as the face slants, (sun-slant); the close map's where it is
;on it, eased to the wide map's, (sun-seen), over its edge, the wide map
;not read where it is not seen; ctexels 0 the wide map's alone; none if
;the maps are off
(defun close-reach :float (:vec3 at close_at facing way :float on texels bias ctexels cbias)
	(if (<= on 0.0) (return 1.0))
	(defq in_c 0.0 lit 1.0 close 1.0)
	(if (> ctexels 0.0) (setq in_c (map-in close_at)))
	(if (> in_c 0.0) (setq close (close-seen close_at ctexels (- (:z close_at) (sun-slant facing way cbias)))))
	(if (>= in_c 1.0) (return close))
	(setq lit (sun-seen at texels (sun-slant facing way bias)))
	(if (> in_c 0.0) (setq lit (mix lit close in_c)))
	lit)
