;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the black ball, a pixel shader for ./level_vertex.shader: black
; chrome, that shows the light of the room high up and little else, its edge as
; if lit from in it, purple or red by which kind it is, and two eyes of that, up on the side it looks to,
; so they are seen from over it. They are slits as it goes about, and wide
; and bright as it is about to go at the ball, ./foe.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

;what every shader of a level is given, as ./ball.shader has it
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover lit_up)
(definput :float sun_on sun_texels sun_bias)

(defvarying :vec3 place facing local skin sun_at)

;what glows of it, the way it looks, along the floor, how lit its eyes are, 0 to 1, and the time
(definput :vec3 ember looks)
(definput :float angry seconds)

(defconst black_tint (vec3 0.1 0.095 0.11))

;how much of an eye is at a place on it, a to its side and b up it, slanted
;down to the middle, wide open or nearly shut
(defun eye-at :float (:float a b open)
	(defq p (abs a) x (/ (- p 0.3) 0.2) y (/ (- b (* 0.45 (- p 0.3))) (mix 0.07 0.17 open)))
	(- 1.0 (ease 0.75 1.05 (sqrt (+ (* x x) (* y y))))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)) d (reflect (- to_eye) n)
		edge (pow (- 1.0 (max (dot n to_eye) 0.0)) 2.5)
		reach (sun-part sun_at n sun sun_on sun_texels sun_bias)
		glint (* reach (+ (* 2.5 (pow (max (dot d sun) 0.0) 400.0)) (* 0.25 (pow (max (dot d sun) 0.0) 20.0))))
		room (* sky_light (+ 0.2 (* 1.6 (ease 0.2 0.95 (:y d)))))
		body (+ (* black_tint (+ room (* 0.4 sun_light reach (max (dot n sun) 0.0)))) (* sun_light glint 0.8))
		beat (+ 0.8 (* 0.2 (sin (* seconds (mix 2.5 14.0 angry)))))
		;the way its eyes face, up from the way it looks, and its side and up
		front (normalize (+ (* 0.75 looks) (vec3 0.0 0.8 0.0))) side (normalize (cross (vec3 0.0 1.0 0.0) front)) over (cross front side)
		near (ease 0.1 0.3 (dot n front))
		eyes (* near (eye-at (dot n side) (dot n over) angry))
		glow (* ember beat (+ (* edge (mix 0.45 1.3 angry)) (* near 0.16 angry))))
	(vec4 (min (* lit_up (+ (mix body (mix ember (vec3 1.0) (+ 0.12 (* 0.3 angry))) (* eyes (mix 0.6 1.0 angry))) glow)) (vec3 1.0)) cover))
