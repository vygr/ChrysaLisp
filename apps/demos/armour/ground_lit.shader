;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's ground and the badlands round it, a pixel shader.
; It goes with ground_vertex.shader.
;
; Each kind of ground painted as ground_paint.shader has it, and marked
; by the battle, damage.inc's map of it: burnt black, strewn with grit, a
; crater's bowl shading as its slope turns it to the light, and the
; deepest of most craters holding water, each its own, from clear to
; muddy, the sky in it and the sun's glint, the more as it is seen
; slantwise, a wet rim round it.
;
; Lit by the day, lib/gpu/day.inc: the light the land is lit by from its
; way, the sun's or the moon's, the sky's from above, and into the haze
; far off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "apps/demos/armour/ground_paint.shader")
(import "apps/demos/armour/shade.shader")
(import "apps/demos/armour/lamps.shader")
(import "lib/gpu/shaders/lights.shader")
(import "lib/gpu/shaders/beacon.shader")

;the way the light comes from and its colour, the sky above, the haze and
;the eye; how big a pixel is at a distance of 1
(definput :vec3 sun daylight above haze eye)
;the light's maps, shade.shader: on or not, and each one's pixels across
;and bias
(definput :float sun_on 0.0)
(definput :float sun_texels 4096.0)
(definput :float sun_bias 0.0001)
(definput :float near_texels 4096.0)
(definput :float near_bias 0.0001)
(definput :float close_texels 4096.0)
(definput :float close_bias 0.0001)

;the phases of the ground's waves, city.inc's (city-height), for
;lamps.shader; how much the lamps are on, 0 by day to 1 by night
(definput :vec4 waves)
(definput :float lamps_on 0.0)
;the lights of what is fired and goes off, lib/gpu/lights.inc, each where
;it is and how bright, and its colour, and if there are any
(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
(definput :float lights_on)
;the mechs' beacons, lib/gpu/lights.inc's (beacons-vals)
(definput :vec4 beacon0 beacon1 beacon2 beacon3)
(definput :vec3 beam0 beam1 beam2 beam3 tone0 tone1 tone2 tone3)
(definput :float beacons_on)
(definput :float pixel)
;the battle's marks, damage.inc: its map of the city, red burnt, green
;grit, blue a crater's depth, of the city half this many metres across
(deftexture damage_map :mip)
(definput :float damage_half 640.0)

(defvarying :vec3 place facing sun_at near_at close_at)
(defvarying :vec4 marks)
(defvarying :float apart far)

;where the haze begins and is whole; the map's texels across, a crater's
;depth at most, the burnt ground's colour, the grit's, and its grains'
;size, a 5th of a metre
(defconst haze_near 1500.0 haze_far 7500.0 damage_texels 1024.0 crater_deep 1.0
	burnt (vec3 0.025 0.022 0.02) grit (vec3 0.40 0.38 0.35) grain 5.0)
;a crater's water: how deep a crater is, of the map's 1, where it holds
;water and how far its wet rim reaches above that; how far across the
;ground its craters' water changes, and how much deeper one must be
;where they are driest; the water's colour clear and muddy
(defconst pool_level 0.5 pool_rim 0.1 pool_patch 12.0 pool_dry 0.6
	clear_water (vec3 0.04 0.06 0.07) muddy_water (vec3 0.17 0.13 0.08))

(defun main :vec4 (:vec2 frag)
	(defq kind (:x marks) foot (* pixel far)
		colour (ground-colour kind (:yzw marks) apart foot) n (normalize facing)
		at (vec2 (:x place) (:z place)) uv (/ (+ at (vec2 damage_half damage_half)) (* 2.0 damage_half))
		water 0.0 clear 0.0)
	;the battle's marks, in the city: burnt, the more the blacker, a little
	;each way of its own; grit, grains of it as much as there is, their mean
	;as a pixel grows wider than they are; a crater darker, its slope
	;turning the ground, of the map either side
	(cond
		((and (> (:x uv) 0.0) (< (:x uv) 1.0) (> (:y uv) 0.0) (< (:y uv) 1.0))
			(defq marked (texture damage_map uv) step (/ 1.0 damage_texels)
				tilt (/ (* crater_deep damage_texels) (* 4.0 damage_half))
				burn (:x marked) strewn (:y marked) dent (:z marked)
				grains (* at grain) speck (lattice2 (floor grains)) tone (lattice2 (+ (floor grains) (vec2 17.0 31.0)))
				cover (mix (clamp (* (- (* strewn 1.8) speck) 3.0) 0.0 1.0) (* strewn 0.6) (clamp (- (* foot grain) 0.5) 0.0 1.0)))
			(setq colour (mix colour burnt (* burn (+ 0.75 (* 0.25 (noise2 (* at 0.7))))))
				colour (mix colour (* grit (+ 0.6 (* 0.7 tone))) cover)
				colour (* colour (- 1.0 (* 0.3 dent)))
				n (normalize (+ n (vec3
					(* tilt (- (:z (texture damage_map (+ uv (vec2 step 0.0)))) (:z (texture damage_map (- uv (vec2 step 0.0))))))
					0.0
					(* tilt (- (:z (texture damage_map (+ uv (vec2 0.0 step)))) (:z (texture damage_map (- uv (vec2 0.0 step))))))))))
			;the water in its deepest, flat, and its wet rim, its shore
			;ragged; drier ground holding less, none where driest, and the
			;water from clear to muddy, each changing smoothly across it
			(defq across (/ at pool_patch)
				level (+ pool_level (* 0.12 (- (noise2 (* at 1.3)) 0.5)) (* pool_dry (ease 0.45 0.7 (noise2 across)))))
			(setq clear (ease 0.25 0.75 (noise2 (+ across (vec2 37.0 91.0))))
				water (clamp (* (- dent level) 30.0) 0.0 1.0)
				colour (* colour (- 1.0 (* 0.45 (clamp (/ (- dent (- level pool_rim)) pool_rim) 0.0 1.0))))
				n (normalize (mix n (vec3 0.0 1.0 0.0) water)))))
	;lit by the day: the light from its way, the sky's from above, a little
	;thrown back off the ground, and into the haze
	(defq lit_by (* (max (dot n sun) 0.0)
			(shade sun_at near_at close_at n sun sun_on sun_texels sun_bias near_texels near_bias close_texels close_bias))
		grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		all (+ (* daylight (* 0.9 lit_by)) (* grey (* 0.7 (+ 0.55 (* 0.45 (:y n))))) (vec3 0.04)))
	;and the street lamps' by night
	(if (> lamps_on 0.0) (setq all (+ all (* lamps_on (lamps place n waves)))))
	;and of what is fired and goes off
	(if (> lights_on 0.0) (setq all (+ all
		(lights-four light0 light1 light2 light3 hue0 hue1 hue2 hue3 place n)
		(lights-four light4 light5 light6 light7 hue4 hue5 hue6 hue7 place n))))
	(if (> beacons_on 0.0) (setq all (+ all
		(beacons-four beacon0 beacon1 beacon2 beacon3 beam0 beam1 beam2 beam3 tone0 tone1 tone2 tone3 place n))))
	;a pool's water, its own colour lit, and the sky in it, the more as it
	;is seen slantwise, from the haze at the horizon to the sky above, the
	;sun's glint where the sun is on it, the less the muddier
	(defq seen (* colour all))
	(cond
		((> water 0.0)
			(defq bounce (reflect (normalize (- place eye)) (vec3 0.0 1.0 0.0))
				sheen (+ 0.04 (* 0.96 (pow (- 1.0 (max (:y bounce) 0.0)) 5.0)))
				sky (+ (mix haze above (clamp (* (:y bounce) 3.0) 0.0 1.0))
					(* daylight (* lit_by (pow (max (dot bounce sun) 0.0) 300.0) 4.0))))
			(setq seen (mix seen (+ (* (mix muddy_water clear_water clear) all (- 1.0 sheen))
				(* sky sheen (+ 0.55 (* 0.45 clear)))) water))))
	(vec4 (mix seen haze (ease haze_near haze_far far)) 1.0))
