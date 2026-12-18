;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's ground and the badlands round it, a pixel shader.
; It goes with ground_vertex.shader.
;
; Each kind of ground painted as ground_paint.shader has it, and marked
; by the battle, damage.inc's map of it: burnt black, strewn with grit, a
; crater's bowl shading as its slope turns it to the light.
;
; Lit by the day, lib/gpu/day.inc: the light the land is lit by from its
; way, the sun's or the moon's, the sky's from above, and into the haze
; far off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "apps/demos/armour/ground_paint.shader")
(import "apps/demos/armour/shade.shader")
(import "apps/demos/armour/lamps.shader")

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

(defun main :vec4 (:vec2 frag)
	(defq kind (:x marks) foot (* pixel far)
		colour (ground-colour kind (:yzw marks) apart foot) n (normalize facing)
		at (vec2 (:x place) (:z place)) uv (/ (+ at (vec2 damage_half damage_half)) (* 2.0 damage_half)))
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
					(* tilt (- (:z (texture damage_map (+ uv (vec2 0.0 step)))) (:z (texture damage_map (- uv (vec2 0.0 step))))))))))))
	;lit by the day: the light from its way, the sky's from above, a little
	;thrown back off the ground, and into the haze
	(defq lit_by (* (max (dot n sun) 0.0)
			(shade sun_at near_at close_at n sun sun_on sun_texels sun_bias near_texels near_bias close_texels close_bias))
		grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		all (+ (* daylight (* 0.9 lit_by)) (* grey (* 0.7 (+ 0.55 (* 0.45 (:y n))))) (vec3 0.04)))
	;and the street lamps' by night
	(if (> lamps_on 0.0) (setq all (+ all (* lamps_on (lamps place n waves)))))
	(vec4 (mix (* colour all) haze (ease haze_near haze_far far)) 1.0))
