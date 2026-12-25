;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the ball, a pixel shader for ./level_vertex.shader: silver, all
; that is round it seen in it. That is six pictures drawn from its middle
; each frame, one each way, ./look.inc, of whatever there is, so nothing
; here knows what a level is made of. A way that goes to the floor is
; looked up where it meets it, near as that is. Cracked, it is so many
; pieces, each a mirror of its own that is turned a little from the rest.
; Heavy, it is of dull iron, never as dark as the black ball, and light, a bubble of pearl.
; Hot, it glows, more and more; melted, it is red hot from its foot up, and then all of it.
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
;motes of light, of that colour, how heavy, 1, or light, -1, and the time
(definput :float whole cracked melted heat weight seconds)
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

(defconst shards 44.0)

;the middle of a piece, a way from the ball's: down a turn round it, evenly
(defun shard :vec3 (:float i)
	(defq y (- 1.0 (/ (+ (* 2.0 i) 1.0) shards)) r (sqrt (- 1.0 (* y y))) a (+ (* 2.4 i) (* 0.9 (lattice2 (vec2 i 7.0)))))
	(vec3 (* r (cos a)) y (* r (sin a))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) line 0.0)
	(when (> cracked 0.0)
		;the piece it is of, the nearest, and how near the next is
		(defq best -2.0 next -2.0 which 0.0 at (normalize (+ (normalize local) (* 0.12 (- (vec3 (noise3 (* local 5.0)) (noise3 (+ (* local 5.0) (vec3 9.0))) (noise3 (+ (* local 5.0) (vec3 19.0)))) (vec3 0.5))))))
		(for (i 0 44)
			(defq near (dot at (shard (float i))))
			(cond
				((> near best) (setq next best best near which (float i)))
				((> near next) (setq next near))))
		;gone, one after another
		(if (> (+ 0.05 (* 0.9 (lattice2 (vec2 which 3.0)))) whole) (return (vec4 0.0)))
		(setq line (- 1.0 (ease 0.0 (* 0.035 cracked) (- best next)))
			n (normalize (+ n (* 0.9 cracked (- (vec3 (lattice2 (vec2 which 11.0)) (lattice2 (vec2 which 23.0)) (lattice2 (vec2 which 31.0))) (vec3 0.5)))))))
	(defq to_eye (normalize (- eye place)) d (reflect (- to_eye) n)
		;as far on as the floor, or as a wall may be
		on (if (< (:y d) -0.02) (min (/ (:y place) (- (:y d))) 6.0) 1.5)
		seen (see (- (+ place (* d on)) (:xyz ball)))
		edge (pow (- 1.0 (max (dot n to_eye) 0.0)) 5.0)
		reach (sun-part sun_at n sun sun_on sun_texels sun_bias)
		glint (* reach (+ (* 2.5 (pow (max (dot d sun) 0.0) 600.0)) (* 0.18 (pow (max (dot d sun) 0.0) 24.0)))))
	(when (> weight 0.0)
		(setq seen (mix seen (+ (* seen (vec3 0.36 0.37 0.4)) (* lit_up (vec3 0.09 0.095 0.11) (+ (* 0.5 sky_light) (* 0.8 sun_light (max 0.0 (dot n sun)))))) weight) glint (* glint (- 1.0 (* 0.5 weight)))))
	(when (< weight 0.0)
		;bands of pale colour that go round it, the more to its edge
		(defq round (* 6.2832 (+ (* 0.9 edge) (* 0.7 (:y local)) (* 0.3 (noise3 (+ (* local 2.0) (vec3 0.0 (* 0.3 seconds) 0.0)))))) sheen (+ (vec3 0.78 0.74 0.8) (* 0.2 (vec3 (cos round) (cos (- round 2.1)) (cos (- round 4.2))))))
		(setq seen (mix seen (+ (* 0.45 seen) (* lit_up sheen (+ (* 0.55 sky_light) (* 0.4 sun_light (max 0.0 (dot n sun)))))) (* -0.85 weight))))
	;broken up, a grain at a time, those about to go alight
	(defq grain (noise3 (+ (* local 9.0) (vec3 0.0 (* seconds -3.0) 0.0))) left (- (* whole 1.2) grain))
	(if (> cracked 0.0) (return (vec4 (min (mix (+ (* seen silver) (* sun_light glint lit_up)) (* 0.9 lit_up (+ sky_light (* 0.5 sun_light))) line) (vec3 1.0)) cover)))
	(when (> heat 0.0)
		(defq warm (* heat (+ 0.75 (* 0.35 (noise3 (+ (* local 3.0) (vec3 0.0 (* seconds -0.8) 0.0)))))))
		(setq seen (+ (* seen (mix (vec3 1.0) (vec3 0.9 0.4 0.25) warm)) (* warm warm (vec3 1.0 0.26 0.03)) (* warm edge (vec3 0.9 0.3 0.08)))))
	(when (> melted 0.0)
		(defq hot (clamp (- (* 2.6 melted) (* 0.8 (+ (:y local) 1.0)) (* 0.5 (noise3 (* local 4.0)))) 0.0 1.0))
		(setq seen (mix seen (mix colour (vec3 1.0 0.86 0.5) (* hot hot 0.7)) (* 0.85 hot)) glint (* glint (- 1.0 hot))))
	(if (< left 0.0) (return (vec4 0.0)))
	(if (< whole 1.0) (setq seen (mix (+ colour (vec3 0.5)) seen (ease 0.0 0.3 left))))
	(vec4 (min (+ (* seen (mix silver (vec3 1.0) edge)) (* sun_light glint lit_up)) (vec3 1.0)) cover))
