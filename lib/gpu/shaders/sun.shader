;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sun's map, functions for a pixel shader to import, lib/gpu/sun.inc:
; how much of the sun reaches a place, by whether anything nearer the sun
; is there, as the map has it. The map is drawn from the sun, all one way,
; each pixel of it how far what is nearest the sun there is, and drawn by
; sun_depth.shader, which packs that in its red and green, 1 less it, so
; a pixel nothing was drawn on, cleared to 0, is as far as can be.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture sun_map)

;how far from the sun, 0 to 1, a pixel of the map says
(defun sun-far :float (:vec4 c)
	(- 1.0 (/ (+ (* (floor (+ (* (:x c) 255.0) 0.5)) 256.0) (floor (+ (* (:y c) 255.0) 0.5))) 65535.0)))

;1 if nothing nearer the sun than d is at pixel i of the map, texels
;across, else 0
(defun sun-open :float (:vec2 i :float texels d)
	(defq open 1.0)
	(if (> d (sun-far (texture sun_map (/ (+ i (vec2 0.5 0.5)) texels)))) (setq open 0.0))
	open)

;how much of the sun reaches a place of four pixels of a map round it,
;how open each is, a b c e, as much of each as it is near, fx fy, so the
;edge of a shade is soft over a pixel, and where on the map it is, u v. A
;shade fades to none over the last tenth of the map, so its edge is not
;seen as a line. For a map of another texture too, whose own function
;finds how open each pixel is
(defun sun-blend :float (:float a b c e fx fy u v)
	(defq s (mix (mix a b fx) (mix c e fx) fy) edge (min (min u (- 1.0 u)) (min v (- 1.0 v))))
	(mix 1.0 s (clamp (* 10.0 edge) 0.0 1.0)))

;the bias of a face at a place, facing the way to the sun at it: more on
;a face slanted to the sun, whose pixel of a map spans more depth
(defun sun-slant :float (:vec3 facing way :float bias)
	(defq ndl (max (dot facing way) 0.05) side (sqrt (max 0.0 (- 1.0 (* ndl ndl)))))
	(* bias (+ 1.0 (min 4.0 (/ side ndl)))))

;how much of the sun reaches a place, 1 all of it to 0 none: at is
;where it is in the sun's view, (sun-lens), worked out by the vertex
;shader, a varying, the view straight so it is right between vertices,
;texels how many pixels the map is across, and bias how much nearer the
;sun a place may be found than it is, so a face is not in its own shade.
;The four pixels of the map round it, (sun-blend). A place off the map is
;in the sun
(defun sun-seen :float (:vec3 at :float texels bias)
	(defq u (+ 0.5 (* 0.5 (:x at))) v (- 0.5 (* 0.5 (:y at))))
	(if (or (< u 0.0) (> u 1.0)) (return 1.0))
	(if (or (< v 0.0) (> v 1.0)) (return 1.0))
	(defq d (- (:z at) bias) x (- (* u texels) 0.5) y (- (* v texels) 0.5)
		i (floor x) j (floor y))
	(sun-blend (sun-open (vec2 i j) texels d) (sun-open (vec2 (+ i 1.0) j) texels d)
		(sun-open (vec2 i (+ j 1.0)) texels d) (sun-open (vec2 (+ i 1.0) (+ j 1.0)) texels d)
		(- x i) (- y j) u v))

;how much of the sun reaches a face at a place, facing the way to the sun
;at it, (sun-seen), if the map is on, its bias as it slants, (sun-slant)
(defun sun-reach :float (:vec3 at facing way :float on texels bias)
	(if (<= on 0.0) (return 1.0))
	(sun-seen at texels (sun-slant facing way bias)))
