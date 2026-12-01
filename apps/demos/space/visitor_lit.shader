;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, a visitor, a pixel shader. It goes with Flight's
; craft_vertex.shader, a part of one of Flight's craft come to look
; round the field.
;
; Its metal shows the world round it as a buoy's does, the sky shader's
; sky, the nebula, the Pillars and the stars, where the way from the eye
; bounces off it, the sun a hard glint and the ship's ping a glint too;
; of the part's tint, with Flight's film over it whose colours run with
; the angle it is seen at. Seams between its panels, and flecks of
; lamps round its rim lit by a wave that runs over them; its lights
; glow of themselves and pulse. Far off it goes into the dark, its
; lights last.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "apps/demos/space/sky_map.shader")

;the way to the sun and its light, the Pillars' light, where the eye is,
;the time, seconds
(definput :vec3 sun sun_light pillars_light eye)
(definput :float time)
;the way to the Pillars, and the size of the sky's map, pixels
(definput :vec3 pillars_at)
(definput :vec2 sky_pixels)
;the ship's ping, where and as bright as it is
(definput :vec3 ping_at ping)
;the part: the colour of its metal, the light it gives, how much of the
;film it has, how many panels across it, 0 for none, and the colour of
;the lamps round its rim, black for none
(definput :vec3 tint glow)
(definput :float film panels)
(definput :vec3 lamps)

(defvarying :vec3 place facing)
(defvarying :float fade)
(defvarying :vec3 local)

;how far a near light reaches, as the rocks have it, and the dark
(defconst nav_reach 80.0)
(defconst dark (vec3 0.0 0.0 0.0))

;a near light seen in polished metal, a hot glint where the bounce goes
;toward it, fading as it is further, as a buoy has it
(defun glint :vec3 (:vec3 p bounce at colour)
	(defq v (- at p) d (length v))
	(/ (* colour (* 3.0 (pow (max (dot bounce (/ v d)) 0.0) 60.0)))
		(+ 1.0 (* (/ d nav_reach) (/ d nav_reach)))))

;how near a line of a grid of n across a value is, 1 on it
(defun seam :float (:float v n)
	(- 1.0 (ease 0.0 0.06 (abs (- (fract (+ (* v n) 0.5)) 0.5)))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)) face (max (dot n to_eye) 0.0)
		bounce (reflect (- to_eye) n)
		;the world seen in it, as in a buoy: the sky, the sun's glint, the ping's
		seen (+ (* (sky-in bounce sky_pixels) 1.6) (* sun_light (* 5.0 (pow (max (dot bounce sun) 0.0) 120.0)))
			(glint place bounce ping_at ping))
		light (+ (* sun_light (max (dot n sun) 0.0)) (* pillars_light (max (dot n pillars_at) 0.0)) (vec3 0.03 0.03 0.04))
		edge (pow (- 1.0 face) 2.0)
		;the film's colours, round the hues as the angle goes
		hue (* 6.283 (+ (* edge 1.5) (* 0.15 (:y n))))
		oil (+ (vec3 0.5) (* 0.5 (vec3 (cos hue) (cos (+ hue 2.094)) (cos (+ hue 4.189)))))
		;the panels, rings round it and lines across, darker at their seams
		round (length (:xz local))
		seams (* (min panels 1.0) (max (seam round panels) (max (seam (:x local) panels) (seam (:z local) panels))))
		metal (* (+ tint (* oil film)) (- 1.0 (* 0.55 seams)))
		colour (+ (* metal seen (+ 0.7 (* 0.5 edge))) (* metal light 0.3))
		pulse (+ 0.7 (* 0.3 (cos (* time 4.0))))
		;the lamps, flecks on the rim, each lit as a wave goes over
		spots (pow (max (* (cos (* (:x local) 22.0)) (cos (* (:z local) 22.0))) 0.0) 4.0)
		rim (* (ease 0.62 0.72 round) (- 1.0 (ease 0.04 0.14 (abs (:y local)))))
		wave (pow (+ 0.5 (* 0.5 (cos (- (* time 5.0) (* 3.0 (+ (:x local) (:z local))))))) 3.0)
		lit (+ (* glow pulse) (* lamps (* spots rim (+ 0.25 (* 1.5 wave))))))
	(vec4 (min (+ (mix colour dark fade) (* lit (- 1.0 (* 0.6 fade)))) (vec3 1.0)) 1.0))
