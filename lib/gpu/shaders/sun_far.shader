;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What every map of the sun is read with, functions for a pixel shader to
; import, whichever map it is, ./sun_map.shader: how far from the sun a
; pixel says, whether a place is on a map, its edge, and the bias of a
; face.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far from the sun, 0 to 1, a pixel of the map says
(defun sun-far :float (:vec4 c)
	(- 1.0 (/ (+ (* (floor (+ (* (:x c) 255.0) 0.5)) 256.0) (floor (+ (* (:y c) 255.0) 0.5))) 65535.0)))

;a shade as much as it is, s, faded to none over the last tenth of the
;map, where on it it is, u v, so its edge is not seen as a line
(defun sun-edge :float (:float s u v)
	(defq edge (min (min u (- 1.0 u)) (min v (- 1.0 v))))
	(mix 1.0 s (clamp (* 10.0 edge) 0.0 1.0)))

;how far in a place at is on a map, 1 from a tenth of it in, falling to 0
;at its edge, 0 off it, or nearer the light than it or further
(defun map-in :float (:vec3 at)
	(defq u (+ 0.5 (* 0.5 (:x at))) v (- 0.5 (* 0.5 (:y at))))
	(if (or (< (:z at) 0.0) (> (:z at) 1.0)) (return 0.0))
	(clamp (* 10.0 (min (min u (- 1.0 u)) (min v (- 1.0 v)))) 0.0 1.0))

;the bias of a face at a place, facing the way to the sun at it: more on
;a face slanted to the sun, whose pixel of a map spans more depth
(defun sun-slant :float (:vec3 facing way :float bias)
	(defq ndl (max (dot facing way) 0.05) side (sqrt (max 0.0 (- 1.0 (* ndl ndl)))))
	(* bias (+ 1.0 (min 4.0 (/ side ndl)))))
