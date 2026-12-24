;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the water of a level that has some, a pixel shader for
; ./water_vertex.shader: clear and pale where it is thin, blue where it has
; heaped up, white along its edge, and nothing but wet sand where it has run
; away from. The fish are in it, and go with it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

(defseen)

;what ./theme.shader's (lit) is given, and the fade, as every theme has
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover lit_up)
(definput :float sun_on sun_texels sun_bias seconds)

(defvarying :vec3 place facing local skin sun_at)

;how far the water has gone east and south, cells, and how fast it goes
(definput :vec4 wash)

(defconst thin (vec3 0.4 1.0 1.0) thick (vec3 0.0 0.13 0.5) thin_night (vec3 0.06 0.24 0.38) thick_night (vec3 0.01 0.06 0.2) foam (vec3 0.92 1.0 1.0))

;the net of light the top of the water throws on what is under it, 0 to 1
(defun net-at :float (:vec2 at)
	(defq a (- 1.0 (abs (- (* 2.0 (noise2 (+ (* 2.3 at) (vec2 (* 0.35 seconds) (* 0.21 seconds))))) 1.0)))
		b (- 1.0 (abs (- (* 2.0 (noise2 (- (* 3.1 at) (vec2 (* 0.27 seconds) (* -0.33 seconds))))) 1.0))))
	(pow (* a b) 5.0))

;the fish there may be at a place of a run, along it and over it, in the
;lane it is, and how much of one, 0 to 1, last. They swim one way in one
;lane and the other in the next, and the water takes them with it
(defun fish-at :vec4 (:float along over gone lane)
	(defq way (if (> (lattice2 (vec2 lane 3.0)) 0.5) 1.0 -1.0) u (* way (- along gone (* way 0.22 seconds))) i (floor (/ u 2.6)) own (lattice2 (vec2 i (+ lane 40.0)))
		x (- u (* 2.6 (+ i 0.3 (* 0.4 own)))) t (+ (* 7.0 seconds) (* 40.0 own)) y (- over (* 0.13 (sin (+ (* 0.9 seconds) (* 20.0 own)))) (* 0.018 (sin (- t (* 20.0 x)))))
		body (- 1.0 (ease 0.85 1.1 (length (vec2 (/ x 0.115) (/ y 0.048)))))
		tail (if (and (< x -0.085) (> x -0.18)) (- 1.0 (ease -0.008 0.008 (- (abs y) (* 0.6 (- -0.075 x))))) 0.0)
		stripe (ease 0.6 0.9 (sin (* 75.0 x))) eye_near (length (vec2 (- x 0.075) (- (abs y) 0.024)))
		tint (mix (mix (vec3 1.0 0.36 0.02) (vec3 1.0 0.85 0.1) (ease 0.6 0.65 own)) (vec3 0.1 0.5 1.0) (ease 0.8 0.85 own)))
	(setq tint (mix (mix tint (vec3 1.0) (* 0.75 stripe)) (vec3 0.02) (- 1.0 (ease 0.008 0.014 eye_near))))
	(vec4 tint (if (> own 0.42) (max body tail) 0.0)))

(defun main :vec4 (:vec2 frag)
	(defq at (:xz local) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) to_eye (normalize (- eye place))
		fast (min 1.0 (length (:zw wash)))
		;small waves on it, more as it goes faster, that go as it does
		gone (- at (:xy wash)) wave_x (sin (+ (* 13.0 (:x gone)) (* 1.7 seconds) (* 3.0 (noise2 (* 2.3 at))))) wave_z (sin (+ (* 12.0 (:y gone)) (* 1.4 seconds) (* 3.0 (noise2 (+ (vec2 7.0 3.0) (* 2.1 at))))))
		rough (+ 0.25 (* 0.75 fast)) deep (+ (:y local) (* 0.012 rough (+ wave_x wave_z)) (* 0.03 (- (noise2 (* 7.0 at)) 0.5)))
		n (normalize (+ (* 2.0 facing) (vec3 (* 0.35 rough (cos (+ (* 13.0 (:x gone)) (* 1.7 seconds)))) 0.0 (* 0.35 rough (cos (+ (* 12.0 (:y gone)) (* 1.4 seconds)))))))
		;a wall's shade is on the sand, that is seen through it, and only a
		;little on its top, or there would be two of each
		reach (mix 0.75 1.0 (sun-part sun_at (normalize facing) sun sun_on sun_texels sun_bias))
		much (- 1.0 (exp (* -4.2 (max deep 0.0)))) there (ease 0.0 0.012 deep)
		;white: along its edge, and where it is thrown up at the end of a run
		speck (noise2 (- (* 11.0 at) (* 4.0 (:xy wash)))) edge (* there (- 1.0 (ease 0.012 0.06 deep)) (ease 0.25 0.6 speck))
		crest (* (ease 0.27 0.42 deep) (+ 0.25 (* 0.75 fast)) (ease 0.28 0.6 (* 1.5 (noise2 (- (* 5.0 at) (* 2.0 (:xy wash)))) (noise2 (+ (* 17.0 at) (* 2.0 (noise2 (* 9.0 at))))))))
		white (clamp (+ (* 0.9 edge) (* 0.85 crest)) 0.0 1.0)
		tint (mix (mix thin thick much) (mix thin_night thick_night much) dark) alpha (mix 0.1 1.0 much))
	;the fish, if it is deep enough, in the runs that are over a cell long,
	;gone before the wall at the end of one
	(defq code (floor (+ (:z skin) 0.5)) open_x (mod code 2.0) open_z (floor (/ code 2.0)) over_x (- (fract (:y at)) 0.5) over_z (- (fract (:x at)) 0.5) lane_x (floor (:y at)) lane_z (+ 100.0 (floor (:x at))) one (vec4 0.0))
	(if (> open_x 0.5) (setq one (* (- 1.0 (ease 0.5 0.8 (abs (:x skin)))) (fish-at (:x at) over_x (:x wash) lane_x))))
	(when (> open_z 0.5)
		(defq more (* (- 1.0 (ease 0.5 0.8 (abs (:y skin)))) (fish-at (:y at) over_z (:y wash) lane_z)))
		(if (> (:w more) (:w one)) (setq one more)))
	(defq swims (* (:w one) (ease 0.04 0.1 deep)))
	(defq colour (lit (mix tint foam white) n to_eye sun sun_light sky_light reach 1.0 0.4 90.0))
	(setq colour (+ colour (* there (net-at (- at (* 0.6 (:xy wash)))) (+ 0.25 (* 0.75 reach)) (mix 0.8 0.35 dark) sun_light (vec3 0.6 0.75 0.7)))
		alpha (max alpha white) colour (mix colour (* (/ (:xyz one) (max (:w one) 0.001)) (+ sky_light (* reach sun_light 0.7))) (* 0.85 swims)) alpha (max alpha (* 0.92 swims)))
	;the sand it has just gone from is dark
	(defq wet (* 0.3 (ease -0.05 0.0 deep)))
	(vec4 (min (* lit_up (mix (* 0.12 tint) colour there)) (vec3 1.0)) (* cover (mix wet alpha there))))
