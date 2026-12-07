;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The cars' sun maps, functions for a pixel shader to import, after
; lib/gpu/shaders/sun.shader: two maps, small, of the cars alone, near
; the eye, drawn each frame as they move, car_sun.shader, so their shade
; is as sharp as they are and goes with them. The near map, wide, of all
; the cars near enough to be seen sharp, and the fine one, a small box of
; it round the car nearest the eye, many times finer, where a
; light car's paint shows the steps of the near one's pixels as its
; shade's edge, ragged and crawling as the cars move through them. Read
; as the sun's map is, (sun-reach), four pixels round a place,
; (sun-blend); the fine map where a place is in its box, the near one
; past it, eased from one to the other over the box's edge, (cars-reach).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture near_map)
(deftexture fine_map)

;1 if no car nearer the sun than d is at pixel i of the map, texels
;across, else 0
(defun near-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture near_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;as (near-open), of the fine map
(defun fine-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture fine_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;how much of the sun the cars leave a face at a place, facing the way to
;the sun at it, of the near map: at is where it is in the map's view,
;(sun-lens), texels how many pixels the map is across, bias as
;(sun-reach). A place off the map is in the sun
(defun near-reach :float (:vec3 at facing way :float texels bias)
	(defq u (+ 0.5 (* 0.5 (:x at))) v (- 0.5 (* 0.5 (:y at))))
	(if (or (< u 0.0) (> u 1.0)) (return 1.0))
	(if (or (< v 0.0) (> v 1.0)) (return 1.0))
	;past the far end of the map's depth, further from the sun than any car
	;in it reaches its shade, is in the sun too: its depth past the empty
	;map's would be found behind it, and the end of the map's box, moving
	;with the eye, would slide as a shade across all there, a bridge, a
	;stand
	(if (> (:z at) 1.0) (return 1.0))
	(defq d (- (:z at) (sun-slant facing way bias)) x (- (* u texels) 0.5) y (- (* v texels) 0.5)
		i (floor x) j (floor y))
	(sun-blend (near-open (vec2 i j) texels d) (near-open (vec2 (+ i 1.0) j) texels d)
		(near-open (vec2 i (+ j 1.0)) texels d) (near-open (vec2 (+ i 1.0) (+ j 1.0)) texels d)
		(- x i) (- y j) u v))

;how much of the sun the cars leave a face at a place, if the maps are
;on: the fine map's four pixels round it, fine_place where it is in that
;map's view, ftexels its pixels across and fbias its bias, where it is in
;the fine map's box, the near map's, (near-reach), where it is not, and
;the two eased over the last tenth of the box, so its edge is not seen
;as a line
(defun cars-reach :float (:vec3 at fine_place facing way :float on texels bias ftexels fbias)
	(if (<= on 0.0) (return 1.0))
	(defq u (+ 0.5 (* 0.5 (:x fine_place))) v (- 0.5 (* 0.5 (:y fine_place))) inside 0.0)
	(if (and (> (:z fine_place) 0.0) (< (:z fine_place) 1.0))
		(setq inside (clamp (* 10.0 (min (min u (- 1.0 u)) (min v (- 1.0 v)))) 0.0 1.0)))
	(defq seen 1.0)
	(when (> inside 0.0)
		(defq d (- (:z fine_place) (sun-slant facing way fbias)) x (- (* u ftexels) 0.5) y (- (* v ftexels) 0.5)
			i (floor x) j (floor y) fx (- x i) fy (- y j))
		(setq seen (mix (mix (fine-open (vec2 i j) ftexels d) (fine-open (vec2 (+ i 1.0) j) ftexels d) fx)
			(mix (fine-open (vec2 i (+ j 1.0)) ftexels d) (fine-open (vec2 (+ i 1.0) (+ j 1.0)) ftexels d) fx) fy)))
	(if (>= inside 1.0) (return seen))
	(mix (near-reach at facing way texels bias) seen inside))
