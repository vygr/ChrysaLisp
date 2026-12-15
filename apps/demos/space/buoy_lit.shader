;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, a marker buoy, a pixel shader. It goes with the rocks'
; rock_vertex.shader, the buoy being a mesh of the farm's as they are.
;
; Metal shows the world round it: the sky as the sky shader has it, the
; nebula, the Pillars over it and the stars, is seen in it where the way
; from the eye bounces off it, and the sun as a hard glint. Its mast
; bare polished metal, all reflection; its float polished metal too, a
; little warmer and lit by the sun and the Pillars as well, the sky in
; it the more at its edges; its fender ring dark and matt, rubber. Its
; lamp on top lit from within, of its light's colour, as bright as it
; is now, a flash or the dim glow between, the hotter toward its middle
; as it faces the eye. Lit as a rock is by what is near: a missile's or
; a blast's light, else the nearest other buoy's lamp, and the ship's
; ping, a glint of each in its metal; and by its own lamp, off its
; middle at the top of its mast, lighting it from there as it flashes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")

;the way to the sun, where the eye is, the sun's light and the
;Pillars', and the way to their middle; the lamp's colour, as bright as
;it is now; the ship's ping, where and as bright as it is now; and its own
;lamp, where it is and the light of it on the buoy
(definput :vec3 sun eye sun_light pillars_light pillars_at lamp ping_at ping own_at own_light)
;the size of the sky's map, pixels
(definput :vec2 sky_pixels)

;where it is, its face and where on the buoy; and the light near it, a
;blast's or another buoy's, rock-buoy
(defvarying :vec3 place facing local buoy_at buoy_light)
(defvarying :float far)

;how far a near light reaches, as the rocks have it
(defconst nav_reach 80.0)

;a near light on a face, as the rocks have it, wrapping a little round
(defun near_light :vec3 (:vec3 p n at colour)
	(defq v (- at p) d (length v) turned (dot n (/ v d)))
	(* colour (/ (+ (max turned 0.0) (* 0.35 (max (/ (+ turned 0.6) 1.6) 0.0)))
		(+ 1.0 (* (/ d nav_reach) (/ d nav_reach))))))

;a near light seen in polished metal, a hot glint where the bounce goes
;toward it, fading as it is further
(defun glint :vec3 (:vec3 p bounce at colour)
	(defq v (- at p) d (length v))
	(/ (* colour (* 3.0 (pow (max (dot bounce (/ v d)) 0.0) 60.0)))
		(+ 1.0 (* (/ d nav_reach) (/ d nav_reach)))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)) face (max (dot n to_eye) 0.0))
	;the lamp, hot at its middle, its colour deeper to its edge
	(if (> (:y local) 0.56)
		(return (vec4 (min (+ (* lamp (+ 0.7 (* 1.3 face face))) (* (vec3 0.25) face face (:x lamp))) (vec3 1.0)) 1.0)))
	(defq bounce (reflect (- to_eye) n)
		;the world seen in it, the sky and the sun's glint
		seen (+ (* (sky-in bounce sky_pixels) 1.6) (* sun_light (* 5.0 (pow (max (dot bounce sun) 0.0) 120.0)))
			(glint place bounce buoy_at buoy_light) (glint place bounce ping_at ping)
			(glint place bounce own_at own_light))
		;how much a glancing look sees, more at its edges
		glance (pow (- 1.0 face) 5.0)
		light (+ (* sun_light (max (dot n sun) 0.0)) (* pillars_light (max (dot n pillars_at) 0.0)) (vec3 0.03 0.03 0.04)
			(near_light place n buoy_at buoy_light) (near_light place n ping_at ping)
			(near_light place n own_at own_light))
		colour (vec3 0.0))
	(cond
		((< (abs (+ (:y local) 0.3)) 0.1)
			;the fender, matt rubber
			(setq colour (* (vec3 0.08 0.08 0.09) light)))
		((> (:y local) 0.1)
			;the mast, polished metal, the world in it, tinted
			(setq colour (+ (* (vec3 0.75 0.77 0.8) seen) (* (vec3 0.05) light))))
		(:t ;the float, polished metal a little warmer, lit as well, the world
			;in it the more at its edges
			(setq colour (+ (* (vec3 0.62 0.6 0.56) seen (+ 0.7 (* 0.3 glance))) (* (vec3 0.3 0.3 0.28) light)))))
	(vec4 (min colour (vec3 1.0)) 1.0))
