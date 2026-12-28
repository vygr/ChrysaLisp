;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive, a car, a pixel shader, of car_vertex.shader.
;
; Each part its own look, kinds.inc: its paint and its second colour a
; metallic with a clear coat over it, the sky and the ground mirrored in
; it, more of them as it is seen edge on, the sun's glint in it and a
; broader glow of the paint's own colour round it, and near the eye flakes
; of the metal that catch the sun; carbon dark, a little of the sky in its
; lacquer; the tyres' rubber black and matt, the faintest broad sheen; the
; alloy of the wheels bright, the sky mirrored in it and a hard glint; a
; dark inside, and the lights at the back red, alight; the canopy's glass
; near black, the sky in it as in the paint's coat and a hard glint; and
; the band round a tyre, yellow, of its rubber. All lit as the land
; is, look.shader, by the sun where the sun's map and the cars' let it
; reach, so each car shades itself and the others, the sky,
; the headlights at night, and into the haze far off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/paint.shader")
(import "apps/demos/drive/near.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/drive/kinds.inc")

(definput :vec3 sun daylight above haze eye lamp lamp_way lamp_side lamp_up)
;how much the headlights are on; and the cars' map, near.shader, on or
;not, how many pixels across, its bias
(definput :float lamps near_on near_texels near_bias fine_texels fine_bias)
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)


(defvarying :vec3 place facing sun_at near_at fine_at colour trim)
(defvarying :float kind fade)

;the ground mirrored below the horizon, of the light of the day; the
;paint's flakes, lib/gpu/shaders/paint.shader, how fine, and how far off
;they are lost; carbon, rubber, alloy and the dark inside,
;their colours, and each glint's tightness and brightness; the light at
;the back, alight
(defconst car_ground (vec3 0.16 0.17 0.13) car_flake 160.0 car_flake_far 25.0
	car_carbon (vec3 0.035 0.037 0.042) car_carbon_tight 90.0
	car_carbon_bright 1.2 car_rubber (vec3 0.03 0.029 0.028)
	car_rubber_tight 5.0 car_rubber_bright 0.02 car_alloy (vec3 0.62 0.63 0.66)
	car_alloy_tight 160.0 car_alloy_bright 6.0
	car_dark (vec3 0.012 0.012 0.013) car_alight (vec3 1.0 0.06 0.04)
	car_glass (vec3 0.008 0.011 0.016) car_glass_sky 0.18 car_glass_tight 220.0
	car_glass_bright 5.0 car_band (vec3 0.62 0.44 0.03))

;what a face mirrors along a way off it: the sky above the horizon, the
;haze at it to the sky overhead, and the ground below
(defun mirrored :vec3 (:vec3 r)
	(defq sky (mix haze above (clamp (* 2.0 (:y r)) 0.0 1.0)))
	(mix (* car_ground daylight) sky (ease -0.04 0.04 (:y r))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) dist (length (- place eye)) v (/ (- place eye) (max dist 0.001))
		r (reflect v n) on (max 0.0 (- 0.0 (dot v n)))
		fresnel (coat-edge on)
		seen (* (sun-reach sun_at n sun sun_on sun_texels sun_bias)
			(cars-reach near_at fine_at n sun near_on near_texels near_bias fine_texels fine_bias))
		more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps)
		toward (max (dot r sun) 0.0) glinted (* seen (max (dot n sun) 0.0))
		base car_dark extra (vec3 0.0))
	(cond
		((kind-to kind +part_accent)
			;the paint or the second colour, a metallic under a clear coat
			(defq paint colour)
			(if (kind-from kind +part_accent) (setq paint trim))
			(setq base (* paint 0.75))
			(defq near (- 1.0 (ease (* 0.4 car_flake_far) car_flake_far dist)))
			(setq extra (coat-seen paint daylight (mirrored r) (* place car_flake) fresnel toward glinted near)))
		((kind-to kind +part_carbon)
			(setq base car_carbon extra (+ (* (mirrored r) (* fresnel 0.5))
				(* daylight (* glinted (pow toward car_carbon_tight) car_carbon_bright)))))
		((kind-to kind +part_rubber)
			(setq base car_rubber extra (* daylight (* glinted (pow toward car_rubber_tight) car_rubber_bright))))
		((kind-to kind +part_alloy)
			(setq base (* car_alloy 0.4) extra (+ (* (mirrored r) car_alloy 0.8)
				(* daylight (* glinted (pow toward car_alloy_tight) car_alloy_bright)))))
		((kind-to kind +part_dark) (setq base car_dark))
		((kind-to kind +part_lamp) (setq base (vec3 0.2 0.0 0.0) extra car_alight))
		((kind-to kind +part_glass)
			(setq base car_glass extra (+ (* (mirrored r) (+ car_glass_sky (* (- 1.0 car_glass_sky) fresnel)))
				(* daylight (* glinted (pow toward car_glass_tight) car_glass_bright)))))
		(:t (setq base car_band extra (* daylight (* glinted (pow toward car_rubber_tight) car_rubber_bright)))))
	(defq lit_colour (lit-seen base n sun daylight above haze fade more seen))
	(vec4 (+ lit_colour (* extra (- 1.0 fade))) 1.0))
