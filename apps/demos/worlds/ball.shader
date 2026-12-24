;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the ball, a pixel shader for ./level_vertex.shader: silver, all
; that is round it seen in it. That is six pictures drawn from its middle
; each frame, one each way, ./look.inc, of whatever there is, so nothing
; here knows what a level is made of. A way that goes to the floor is
; looked up where it meets it, near as that is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn and how lit the
;level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover lit_up)
(definput :float sun_on sun_texels sun_bias)

(defvarying :vec3 place facing local skin sun_at)


;how much of the ball there is, less than 1 as a jump takes it, when it is
;motes of light, of that colour, and the time
(definput :float whole seconds)
(definput :vec3 colour)

;what is seen from the ball's middle east, west, up, down, south and north
(deftexture see_east)
(deftexture see_west)
(deftexture see_up)
(deftexture see_down)
(deftexture see_south)
(deftexture see_north)

(defconst silver (vec3 0.95 0.96 0.98))

;where a way is on a picture, a and b how far across and up it goes for
;m on, kept off the edge, past which it goes round
(defun see-at :vec2 (:float a b m)
	(vec2 (clamp (+ 0.5 (/ (* 0.5 a) m)) 0.002 0.998) (clamp (- 0.5 (/ (* 0.5 b) m)) 0.002 0.998)))

(defun see :vec3 (:vec3 d)
	(defq a (abs d) out (vec4 0.0))
	(cond
		((and (>= (:x a) (:y a)) (>= (:x a) (:z a)))
			(if (> (:x d) 0.0) (setq out (texture see_east (see-at (:z d) (:y d) (:x a))))
				(setq out (texture see_west (see-at (- (:z d)) (:y d) (:x a))))))
		((>= (:y a) (:z a))
			(if (> (:y d) 0.0) (setq out (texture see_up (see-at (:x d) (:z d) (:y a))))
				(setq out (texture see_down (see-at (:x d) (- (:z d)) (:y a))))))
		(:t (if (> (:z d) 0.0) (setq out (texture see_south (see-at (- (:x d)) (:y d) (:z a))))
				(setq out (texture see_north (see-at (:x d) (:y d) (:z a)))))))
	(:xyz out))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)) d (reflect (- to_eye) n)
		;as far on as the floor, or as a wall may be
		on (if (< (:y d) -0.02) (min (/ (:y place) (- (:y d))) 6.0) 1.5)
		seen (see (- (+ place (* d on)) (:xyz ball)))
		edge (pow (- 1.0 (max (dot n to_eye) 0.0)) 5.0)
		reach (sun-part sun_at n sun sun_on sun_texels sun_bias)
		glint (* reach (+ (* 2.5 (pow (max (dot d sun) 0.0) 600.0)) (* 0.18 (pow (max (dot d sun) 0.0) 24.0)))))
	;broken up, a grain at a time, those about to go alight
	(defq grain (noise3 (+ (* local 9.0) (vec3 0.0 (* seconds -3.0) 0.0))) left (- (* whole 1.2) grain))
	(if (< left 0.0) (return (vec4 0.0)))
	(if (< whole 1.0) (setq seen (mix (+ colour (vec3 0.5)) seen (ease 0.0 0.3 left))))
	(vec4 (min (+ (* seen (mix silver (vec3 1.0) edge)) (* sun_light glint lit_up)) (vec3 1.0)) cover))
