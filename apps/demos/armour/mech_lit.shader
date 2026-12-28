;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, its mechs and tanks, a pixel shader. It goes with
; mech_vertex.shader, what a face is of as mech.inc has it: the first
; paint and the second, a metallic under a clear coat,
; lib/gpu/shaders/paint.shader, with the joints of its plates and chips
; down to the metal; bare metal, which mirrors the sky and the street as
; the windows do, mirror.shader, so does its glass; its lights and its
; guns' rings, aglow red, its missiles' noses green, and its beacon,
; lib/gpu/shaders/beacon.shader. Hurt, it is
; scorched. Every mark is of where it is on its own bone, or its own link of
; a track, so it goes with it. Lit as the buildings are, building_lit.shader, and into the haze.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/paint.shader")
(import "apps/demos/armour/shade.shader")
(import "apps/demos/armour/lamps.shader")
(import "apps/demos/armour/mirror.shader")
(import "lib/gpu/shaders/lights.shader")
(import "lib/gpu/shaders/beacon.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/armour/kinds.inc")

(definput :vec3 sun daylight above haze eye)
(definput :float pixel night)
(definput :vec4 waves)
(definput :float sun_on 0.0)
(definput :float sun_texels 4096.0)
(definput :float sun_bias 0.0001)
(definput :float near_texels 4096.0)
(definput :float near_bias 0.0001)
(definput :float close_texels 4096.0)
(definput :float close_bias 0.0001)
(definput :float lamps_on 0.0)
(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
(definput :float lights_on)
;the mechs' beacons, lib/gpu/lights.inc's (beacons-vals)
(definput :vec4 beacon0 beacon1 beacon2 beacon3)
(definput :vec3 beam0 beam1 beam2 beam3 tone0 tone1 tone2 tone3)
(definput :float beacons_on)

(defvarying :vec3 place facing sun_at near_at close_at)
(defvarying :vec3 stood square ahead)
(defvarying :vec4 paint trim)
(defvarying :float of apart far)

;the metal, and how much it mirrors flat on and more edge on; the paint's
;flakes, how fine and how far off they are lost
(defconst steel (vec3 0.46 0.48 0.5) soot (vec3 0.03 0.028 0.025) glass_dark (vec3 0.03 0.06 0.08)
	flake 45.0 flake_far 90.0)

;how much of a pixel a joint of the plates, one each so far along x, covers
(defun plate-joint :float (:float x each foot)
	(defq d (* each (- 0.5 (abs (- (fract (/ x each)) 0.5)))))
	(* (- 1.0 (clamp (/ (- d 0.012) (max foot 0.01)) 0.0 1.0)) (clamp (- 1.5 (* foot 8.0)) 0.0 1.0)))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) d (normalize (- place eye)) foot (* pixel far) a (abs square) on (max 0.0 (- 0.0 (dot n d)))
		r (reflect d n) toward (max 0.0 (dot r sun)) wall steel lit_up 0.0 over (vec3 0.0) glow (vec3 0.0)
		;across the face it is on
		across (vec2 (:z stood) (:y stood))
		rough (noise3 (+ (* stood 2.3) (* apart 40.0)))
		speck (mix 0.5 (noise3 (+ (* stood 11.0) (* apart 17.0))) (clamp (- 1.5 (* foot 12.0)) 0.0 1.0))
		open (shade sun_at near_at close_at sun_on sun_texels sun_bias near_texels near_bias close_texels close_bias)
		glinted (* (max 0.0 (dot n sun)) open) metal 1.0
		clean (- 1.0 (clamp (* 3.0 (- (* (:w paint) 1.3) rough)) 0.0 0.92)))
	(if (> (:z a) (max (:x a) (:y a))) (setq across (vec2 (:x stood) (:y stood))))
	(if (> (:y a) (max (:x a) (:z a))) (setq across (vec2 (:x stood) (:z stood))))
	(cond
		((kind-to of +mech_of_second)
			(defq hue (:xyz paint))
			(if (kind-from of +mech_of_second) (setq hue (:xyz trim)))
			;its plates' joints, and here and there a chip to the metal
			(defq seams (max (plate-joint (:x across) 0.9 foot) (plate-joint (:y across) 0.75 foot))
				chipped (clamp (* 10.0 (- (+ (* rough 0.45) (* speck 0.55)) 0.72)) 0.0 1.0)
				over_it (mix (* (vec3 0.16 0.17 0.17) daylight) (mix haze above (clamp (* 2.0 (:y r)) 0.0 1.0)) (ease -0.04 0.04 (:y r))))
			(setq metal chipped wall (* hue (* 0.75 (- 1.0 (* 0.7 seams))))
				over (* (- 1.0 chipped) (- 1.0 seams) (coat-seen hue daylight over_it (* stood flake) (coat-edge on) toward glinted (- 1.0 (ease (* 0.4 flake_far) flake_far far))))))
		((kind-to of +mech_of_metal) (setq metal 1.0))
		((kind-to of +mech_of_glass) (setq wall glass_dark lit_up 0.5 metal 0.0
			over (* (sky-in d n place sun daylight above haze waves pixel far lamps_on) (+ 0.4 (* 0.5 (* (- 1.0 on) (- 1.0 on)))))))
		((kind-to of +mech_of_glow) (setq glow (vec3 2.2 0.3 0.12) wall (vec3 0.0) metal 0.0))
		((kind-to of +mech_of_nose) (setq glow (vec3 0.25 1.5 0.15) wall (vec3 0.0) metal 0.0))
		(:t ;amber as it looks about, and with the walker seen the colour of
			;its paint, at its brightest
			(defq coat (:xyz paint) lamp_tone (mix beacon_colour (/ coat (max (max (:x coat) (:y coat)) (:z coat))) (:w trim)))
			(setq wall (* lamp_tone 0.5) metal 0.0
			glow (beacon-lamp lamp_tone n (- 0.0 d) (pow (max (- 0.0 (dot (normalize ahead) d)) 0.0) 12.0)))))
	;bare metal, the sky and the street in it as in the windows, its
	;roughness a little over it, and the sun's glint
	(if (> metal 0.0)
		(setq wall (mix wall (* steel (+ 0.25 (* 0.2 speck))) metal)
			over (+ over (* metal (+ (* (sky-in d n place sun daylight above haze waves pixel far lamps_on) steel (+ 0.55 (* 0.35 (* (- 1.0 on) (- 1.0 on)))) (+ 0.8 (* 0.4 speck)))
				(* daylight (* glinted (pow toward 60.0) 2.0)))))))
	;scorched where it is hurt
	(setq wall (mix soot wall clean) over (* over clean))
	(defq grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		all (+ (* daylight (* 0.9 glinted)) (* grey (* 0.7 (+ 0.55 (* 0.45 (:y n))))) (vec3 0.04)))
	(if (> lamps_on 0.0) (setq all (+ all (* lamps_on (lamps place n waves)))))
	(if (> lights_on 0.0) (setq all (+ all
		(lights-four light0 light1 light2 light3 hue0 hue1 hue2 hue3 place n)
		(lights-four light4 light5 light6 light7 hue4 hue5 hue6 hue7 place n))))
	(if (> beacons_on 0.0) (setq all (+ all
		(beacons-four beacon0 beacon1 beacon2 beacon3 beam0 beam1 beam2 beam3 tone0 tone1 tone2 tone3 place n))))
	(defq colour (+ (* wall (mix all (vec3 1.0) lit_up)) over glow))
	(vec4 (mix colour haze (ease haze_near haze_far far)) 1.0))
