;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what a maze in a space station is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past it, which is only ever
; in the ball. A round hall of white panels, its ribs and a long window, and over it, where the
; ball sees most, a ring of light, and by night a roof of glass, the
; planet, ./space.shader, over all.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./space.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

;the planet it is over, ./look.inc's (look-planet-vals): its middle from the
;eye, in its radii; how high over it the light is, of how high it is over
;the level; its pole, the way out at its longitude 0, its maps' sizes, its
;air's colours, the clock of its weather, its storms, and its rings, as
;lib/gpu/shaders/planet.shader and planet_rings.shader have them
(definput :vec3 planet pole meridian)
(definput :float space_high cloud_clock)
(definput :vec2 planet_pixels cloud_pixels)
(definput :vec3 air_blue air_red)
(definput :vec4 storm0 storm1 storm2 ring)
(definput :vec3 ring_light ring_dark)

(defvarying :vec2 screen)

;what is seen of it out of a window, off so far from the planet's middle
(defun space-by :vec3 (:vec2 off)
	(space-seen (+ off (/ (:xz planet) (- (:y planet)))) planet (normalize (* sun_room (vec3 1.0 space_high 1.0))) pole meridian planet_pixels cloud_pixels air_blue air_red cloud_clock storm0 storm1 storm2 ring ring_light ring_dark))

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		up_it (/ (:y d) (max (length (:xz d)) 0.001)) turn (* 0.6366 (+ (atan2 (:z d) (:x d)) 3.1416)) over (/ (:xz d) (max (:y d) 0.05)) r (length over)
		blue (vec3 0.16 0.55 1.0) wall (mix (vec3 0.8 0.82 0.84) (vec3 0.07 0.085 0.11) dark)
		;the wall's panels, and a lit line along it
		p (abs (- (fract (vec2 (* 4.0 turn) (* 2.5 up_it))) (vec2 0.5))) seam (ease 0.455 0.485 (max (:x p) (:y p)))
		colour (+ (* wall (- 1.0 (* 0.7 seam)) (+ 0.75 (* 0.25 (ease -0.2 0.8 up_it)))) (* (mix (vec3 1.0) blue dark) (- 1.0 (ease 0.015 0.04 (abs (- up_it 0.12)))))))
	;the long window in it, half the way round
	(defq wx (abs (- (fract (* 0.25 turn)) 0.5)) wy (abs (- up_it 0.62)))
	(when (and (< wx 0.26) (< wy 0.3))
		(setq colour (if (or (> wx 0.253) (> wy 0.275) (< (abs (- (fract (* 3.0 turn)) 0.5)) 0.025)) (* 0.35 wall) (space-by (vec2 (- (* 1.5 turn) 3.45) (- 0.3 up_it))))))
	;the roof: a ring of light, a dark hub, ribs to it, and glass by night
	(when (< r 0.95)
		(defq rib (abs (- (fract (* 2.0 turn)) 0.5)) roof (* wall (- 1.0 (* 0.6 (ease 0.46 0.48 rib)))) hoop (- 1.0 (ease 0.05 0.075 (abs (- r 0.55)))))
		(setq colour (if (or (> rib 0.47) (> r 0.9)) (* 0.8 wall) (mix roof (space-by (- (* 0.9 over) (vec2 0.25 -0.2))) dark)))
		(setq colour (+ colour (* (mix (vec3 1.4) (* 0.6 blue) dark) hoop)))
		(if (< r 0.12) (setq colour (* 0.4 wall))))
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.2 (ease 0.97 0.99 to)) (* 0.25 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
