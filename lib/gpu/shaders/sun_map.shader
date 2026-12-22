;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A map of the sun read, functions for a pixel shader to import under the
; name of the map, as many maps as it has:
;
;	(import "lib/gpu/shaders/sun_map.shader" near)
;
; gives it the texture near_map and (near-open) (near-seen) (near-four).
; The sun's own is ./sun.shader's, the close one's ./close.shader's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sun_far.shader")

(deftexture @_map)

;1 if nothing nearer the sun than d is at pixel i of the map, texels
;across, else 0: a pixel nothing was drawn on is open, even to a place
;further than the map is deep, as a place off its sides is lit
(defun @-open :float (:vec2 i :float texels d)
	(defq open 1.0 far (sun-far (texture @_map (/ (+ i (vec2 0.5 0.5)) texels))))
	(if (and (< far 1.0) (> d far)) (setq open 0.0))
	open)

;a row of four pixels of the map, from i j, how open each is, weighed as
;the edge of a box three pixels wide, as much of the first and last as
;the place is near them, fx
(defun @-row :float (:float i j texels d fx)
	(+ (* (- 1.0 fx) (@-open (vec2 i j) texels d)) (@-open (vec2 (+ i 1.0) j) texels d)
		(@-open (vec2 (+ i 2.0) j) texels d) (* fx (@-open (vec2 (+ i 3.0) j) texels d))))

;how much of the sun reaches a place at on the map, 1 all to 0 none, its
;pixels texels across, d how deep it is less its bias: the sixteen
;pixels round it, a box of three about it, so the edge of a shade is
;soft over three pixels, and a straight edge's shade has no steps of
;the pixels. A sub-frame reads the map where its place is, the frame's
;jitter having moved that as much as its pixel covers, so the steps that
;are left, each sub-frame's in another place, are smoothed in their
;mean, near or far, and the edge steps no way as the sub-frames turn
(defun @-seen :float (:vec3 at :float texels d)
	(defq x (- (* (+ 0.5 (* 0.5 (:x at))) texels) 0.5) y (- (* (- 0.5 (* 0.5 (:y at))) texels) 0.5)
		i (floor x) j (floor y) fx (- x i) fy (- y j) i0 (- i 1.0))
	(/ (+ (* (- 1.0 fy) (@-row i0 (- j 1.0) texels d fx)) (@-row i0 j texels d fx)
		(@-row i0 (+ j 1.0) texels d fx) (* fy (@-row i0 (+ j 2.0) texels d fx))) 9.0))

;as (@-seen), of the four pixels round it, as much of each as it is near,
;soft over one pixel, a quarter of the reads
(defun @-four :float (:vec3 at :float texels d)
	(defq x (- (* (+ 0.5 (* 0.5 (:x at))) texels) 0.5) y (- (* (- 0.5 (* 0.5 (:y at))) texels) 0.5)
		i (floor x) j (floor y) fx (- x i) fy (- y j))
	(mix (mix (@-open (vec2 i j) texels d) (@-open (vec2 (+ i 1.0) j) texels d) fx)
		(mix (@-open (vec2 i (+ j 1.0)) texels d) (@-open (vec2 (+ i 1.0) (+ j 1.0)) texels d) fx) fy))
