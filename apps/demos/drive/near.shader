;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The cars' sun map, functions for a pixel shader to import, after
; lib/gpu/shaders/sun.shader: a second map, small, of the cars alone,
; near the eye, drawn each frame as they move, car_sun.shader, so their
; shade is as sharp as they are and goes with them. Read as the sun's map
; is, (sun-reach), its four pixels round a place, (sun-blend).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture near_map)

;1 if no car nearer the sun than d is at pixel i of the map, texels
;across, else 0
(defun near-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture near_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;how much of the sun the cars leave a face at a place, facing the way to
;the sun at it, if the map is on: at is where it is in the map's view,
;(sun-lens), texels how many pixels the map is across, bias as
;(sun-reach). A place off the map is in the sun
(defun near-reach :float (:vec3 at facing way :float on texels bias)
	(if (<= on 0.0) (return 1.0))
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
