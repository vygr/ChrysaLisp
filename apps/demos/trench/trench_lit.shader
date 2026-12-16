;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the trench and the station's face, a pixel shader. It goes
; with trench_vertex.shader.
;
; Metal plates, a grid of them by how far along the ring and round the
; section, each its own tint and polish of a hash of which it is, the
; seams between them dark, fading to the mean of the plate as they come
; too fine for a pixel. Each plate one of the sixteen designs of the sheet
; ./bake_panels.lisp makes, mirrored or not, of its hash: its bump, the
; slopes of its face, bevels, recesses, vents, bolts, rivets and
; scratches, bending the face the light sees, and its paint, the GPU's
; smaller copies of the sheet making them fade to a flat plate far off;
; each plate of a family of colour, the steel, bluer, warmer, darker or
; lighter. Over them all tarnish, by noise of where a place is, never
; repeating, as Drive's trees are tinted: blotches lighter and darker,
; browner and bluer, and finer streaks, each gone as a pixel grows near
; as wide as it is, so none shimmers. Lit by the sun and the nebula's glow, and the sky
; and the sun's glint seen in the metal, the more at a glancing look.
;
; The ring and the trench are shapes known, so the sun's shade on them is
; worked out here, not looked up: the sun is fixed in the trench's own
; frame, and a place in the trench is lit if the way from it to the sun
; leaves by the trench's mouth. What stands in the trench and on the face,
; the bridges, the braces and the buildings, throws its shade by the sun's
; map, lib/gpu/sun.inc, drawn by the GPU each frame. The sky is seen in the metal where its way
; sees out, the station itself where it meets the ring's far side. Far off,
; out to a quarter of the ring, it fades into the dark of the station
; against the sky.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/sdf.shader")
(import "./trench.shader")

;the sheet of the plates' designs, four by four: the bump, the slopes
;across and down, 1/2 flat, and how open, and the paint, about 1/2
(deftexture panel_bump :mip)
(deftexture panel_paint :mip)

;the way to the sun in the trench's own frame, across, up and along, the
;seed's, so every stretch of it is lit the same way, the sky turning with
;the run as if the ring turned with it; its light, the nebula's way and
;light, the eye; the size of the sky's map, and the cosine and sine of the
;turn of the world to the sky; where the fade begins and ends; how big a
;pixel is at a distance of 1
(definput :vec3 sun sun_light pillars_at pillars_light eye)
(definput :vec2 sky_pixels fade)
;the world's three axes as the sky has them, fixed
(definput :vec3 sky_x sky_y sky_z)
(definput :float pixel seconds)
;the four bolts nearest and the four flashes, each where it is and how
;bright, 0 none, and its colour
(definput :vec4 bolt0 bolt1 bolt2 bolt3 bolt4 bolt5 bolt6 bolt7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)


;the sun's map: on or not, how many pixels across, and the bias, a
;pixel of it across, of its depth
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)

;what ./trench.shader is given: the ring's radius, the half width of the
;trench and of the ring's band; which beacons are out, the base of their
;window, the left row's and the right's
(definput :float ring_radius half_wide band)
(definput :vec3 beacons_off)

(defvarying :vec3 place facing marks sun_at)
(defvarying :float far)

(defconst steel (vec3 0.40 0.42 0.45) seam_wide 0.06 dark (vec3 0.012 0.013 0.016)
	;how much of the sky the walls and floor show, of what the face shows
	trench_shine 0.55
	;the designs across the sheet, how far a full slope of the bump bends
	;the face; the tarnish's blotches and streaks, so many metres across,
	;and how much lighter or darker each makes the metal
;every plate's edges bevelled down to its seams, so wide, and how far
	;they tilt the face; a lit window's frame, so wide round its glass, how
	;far it tilts the face, how much darker it is, and where the glass
	;begins, a part of the plate across and down
	bevel_wide 0.08 bevel_tilt 0.7 frame_wide 0.3 frame_tilt 0.9 frame_dark 0.55 glass_u 0.14 glass_v 0.21
;the polished plates, their share, how dark their own metal is under
	;what they mirror, and how much they mirror; the dull plates' polish,
	;and how much of the glancing sheen they keep
	shiny_share 0.0625 shiny_dark 0.45 shiny_mirror 0.9 dull_polish 0.06 dull_glance 0.45
	designs 4.0 bump_bend 3.2 tarnish_big 9.0 tarnish_much 0.5 streak_wide 0.7 streak_long 5.0 streak_much 0.22
	;the lit windows, their share of the wall's plates, warm
	window_share 0.06 window_colour (vec3 1.0 0.78 0.5)
	;a target's bands round its sides, red, a green building's green, one
	;a hit it has left, how far
	;from its middle a band reaches, metres, how bright and how fast they
	;beat
	target_colour (vec3 1.0 0.16 0.06) green_colour (vec3 0.15 1.0 0.3) target_half 0.7 target_bright 1.8 target_beat 4.0
	;how far the bolts' light reaches
	bolt_reach 12.0)

;the light of a bolt of a colour on a place of its normal; none from one
;not there, or so far off it would be under a hundredth
(defun bolt_light :vec3 (:vec4 b :vec3 hue p n)
	(defq v (- (:xyz b) p) dd (dot v v))
	(if (> dd (* (:w b) (* 100.0 bolt_reach bolt_reach))) (return (vec3 0.0)))
	(defq d (max (sqrt dd) 0.5)
		fall (/ (:w b) (+ 1.0 (* (/ d bolt_reach) (/ d bolt_reach)))))
	(* hue (* fall (+ (max (dot n (/ v d)) 0.0) 0.15))))

;how much of a layer of a size is kept where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun layer-keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;a plate's family of colour, of a number 0 to 1: the steel, bluer,
;warmer, darker or lighter
(defun family :vec3 (:float x)
	(if (< x 0.45) (return (vec3 1.0)))
	(if (< x 0.65) (return (vec3 0.90 0.97 1.10)))
	(if (< x 0.8) (return (vec3 1.08 1.0 0.90)))
	(if (< x 0.92) (return (vec3 0.6 0.62 0.66)))
	(vec3 1.22 1.22 1.24))

;the tarnish on the metal at m, how far along the ring and round the
;section, a pixel foot wide there: blotches lighter and darker, browner
;where it has weathered, bluer where heat has touched it, and streaks
;down it, each kept as near as it is not finer than a pixel
(defun tarnish :vec3 (:vec2 m :float foot kind)
	(defq out (vec3 1.0) keep (layer-keep tarnish_big foot) fine (layer-keep streak_wide foot))
	(when (> keep 0.0)
		(defq q (+ (/ m tarnish_big) (vec2 (* kind 31.0) 0.0))
			light (- (+ (* 0.6 (noise2 q)) (* 0.4 (noise2 (* q 2.7)))) 0.5)
			brown (ease 0.5 0.8 (noise2 (+ (* q 0.6) (vec2 17.0 3.0))))
			blue (ease 0.55 0.85 (noise2 (+ (* q 0.8) (vec2 41.0 9.0)))))
		(setq out (mix (vec3 1.0) (* (vec3 (+ 1.0 (* tarnish_much light)))
				(mix (vec3 1.0) (vec3 1.15 0.95 0.75) (* 0.6 brown)) (mix (vec3 1.0) (vec3 0.85 0.95 1.2) (* 0.5 blue)))
			keep)))
	(when (> fine 0.0)
		(setq out (* out (+ 1.0 (* streak_much fine
			(- (noise2 (+ (vec2 (/ (:x m) streak_wide) (/ (:y m) streak_long)) (vec2 (* kind 7.0) 5.0))) 0.5))))))
	out)

;the slope of a bevel down to an edge, e how far from it, 1 at the
;edge and none past the bevel
(defun bevel :float (:float e)
	(- 1.0 (ease 0.0 bevel_wide e)))

;the slope of a window's frame across it, e how far from the plate's
;edge, g how far its glass is: up from the plate and down to the glass,
;none off it
(defun frame-rise :float (:float e g)
	(defq t (/ (- e (- g frame_wide)) frame_wide))
	(if (or (< t 0.0) (> t 1.0)) (return 0.0))
	(cos (* 3.1416 t)))

;how far inside a window's frame, e how far from the plate's edge, g how
;far its glass is
(defun framed :float (:float e g)
	(ease (- g frame_wide 0.02) (- g frame_wide) e))

;the wall across the trench as a polished plate at p sees it along d, the
;place so far along and deep, the ways along and up there, the sun's way:
;where d meets that wall, lit by the sun if it faces it and the mouth lets
;it in, by the lamps' pools there and the dim light everywhere, a plain
;wall, its plates' mean; none where d runs along the trench or away
(defun wall-across :vec3 (:vec3 p d way up sun_here :float along depth)
	(if (< (abs (:z d)) 0.05) (return (vec3 0.0)))
	(defq side -1.0)
	(if (> (:z d) 0.0) (setq side 1.0))
	(defq wall (* side half_wide) t (/ (- wall (:z p)) (:z d)))
	(if (< t 0.0) (return (vec3 0.0)))
	(defq at (+ p (* d t)) n (vec3 0.0 0.0 (- side))
		lamp_light (:xyz (lamps (+ along (* t (dot d way))) wall (- depth (* t (dot d up))) half_wide n way up)))
	(* steel (+ (* sun_light (* (max (dot n sun_here) 0.0) (mouth at sun_here ring_radius half_wide)))
		(vec3 0.06 0.063 0.075) lamp_light)))

(defun main :vec4 (:vec2 frag)
	(defq kind (:z marks) n (normalize facing) to_eye (normalize (- eye place)) face (max (dot n to_eye) 0.0)
		;the sun of the trench's frame here: up in toward the axis, across
		;the ring's axis, along the way round
		up (- (normalize (vec3 (:x place) (:y place) 0.0))) way (cross up (vec3 0.0 0.0 1.0))
		sun_here (+ (* (vec3 0.0 0.0 1.0) (:x sun)) (* up (:y sun)) (* way (:z sun)))
		lit (* (mouth place sun_here ring_radius half_wide) (sun-reach sun_at n sun_here sun_on sun_texels sun_bias))
		;the plates: on the face big, on the walls and floor smaller; how much
		;of the face a kind is, and of the floor
		on_face (clamp (- 1.0 (* 2.0 kind)) 0.0 1.0) on_floor (clamp (- kind 1.0) 0.0 1.0)
		size (mix (mix (vec2 4.0 2.5) (vec2 6.0 6.0) on_face) (vec2 4.0 3.0) on_floor)
		at (/ (:xy marks) size) cell (floor at) f (fract at)
		;each plate its own, faded to the mean as a plate grows smaller than a
		;few pixels, so far off they do not shimmer
		;a pixel's reach on the plate, the longer the more glancing the look
		foot (/ (* far pixel) (max face 0.3)) plain (ease (* 0.1 (:y size)) (* 0.5 (:y size)) foot)
		h (mix (hash (+ (* (:x cell) 12.9898) (* (:y cell) 78.233) (* kind 37.0))) 0.5 plain)
		h2 (mix (hash (+ (* (:x cell) 39.346) (* (:y cell) 11.135) 5.0)) 0.3 plain)
		;how far the place is from each of the plate's edges, along and round
		u0 (* (:x f) (:x size)) u1 (* (- 1.0 (:x f)) (:x size))
		v0 (* (:y f) (:y size)) v1 (* (- 1.0 (:y f)) (:y size))
		;a lit window's plate, a wall's now and then, its own: no design, its
		;glass in a frame
		pane (* (- 1.0 on_face) (- 1.0 on_floor) (- 1.0 (ease window_share (+ window_share 0.01)
			(hash (+ (* (:x cell) 7.31) (* (:y cell) 91.7) 3.0)))))
		;a polished plate now and then, plain and dark, mirroring the sky, none
		;a window; far off the share of them, so it does not shimmer
		shiny (mix (* (- 1.0 pane) (- 1.0 (ease shiny_share (+ shiny_share 0.01)
			(hash (+ (* (:x cell) 13.7) (* (:y cell) 2.93) (* kind 5.0) 21.0))))) shiny_share plain)
		;the plate's design of the sheet and its mirroring, its bump and its
		;paint, and the face bent by its slopes, across along the ring and
		;round the section
		design (floor (* 16.0 (hash (+ (* (:x cell) 3.17) (* (:y cell) 51.3) (* kind 11.0) 7.0))))
		flip_u (floor (* 2.0 (hash (+ (* (:x cell) 1.91) (* (:y cell) 23.7) 2.0))))
		flip_v (floor (* 2.0 (hash (+ (* (:x cell) 8.37) (* (:y cell) 4.19) 9.0))))
		sheet (/ (+ (vec2 (mod design designs) (floor (/ design designs)))
			(vec2 (mix (:x f) (- 1.0 (:x f)) flip_u) (mix (:y f) (- 1.0 (:y f)) flip_v))) designs)
		bump (texture panel_bump sheet) paint (mix (* 2.0 (:xyz (texture panel_paint sheet))) (vec3 1.0) (max pane shiny))
		sheet_slope (* (- (:xy bump) (vec2 0.5 0.5)) (* 2.0 bump_bend) (vec2 (- 1.0 (* 2.0 flip_u)) (- 1.0 (* 2.0 flip_v))))
		gu (* glass_u (:x size)) gv (* glass_v (:y size))
		in_u (min (framed u0 gu) (framed u1 gu)) in_v (min (framed v0 gv) (framed v1 gv))
		frame_keep (* pane (layer-keep frame_wide foot))
		frame_slope (* frame_tilt frame_keep (vec2 (* in_v (- (frame-rise u0 gu) (frame-rise u1 gu)))
			(* in_u (- (frame-rise v0 gv) (frame-rise v1 gv)))))
		;the plate's edges bevelled down to the seams, kept as near as a
		;bevel is not finer than a pixel
		edge_slope (* bevel_tilt (layer-keep bevel_wide foot) (vec2 (- (bevel u0) (bevel u1)) (- (bevel v0) (bevel v1))))
		slope (+ (* sheet_slope (- 1.0 (max pane shiny))) frame_slope edge_slope)
		tu (normalize (- way (* n (dot way n)))) tv (cross n tu)
		nb (normalize (- n (+ (* tu (:x slope)) (* tv (:y slope)))))
		;its family of colour, and the tarnish over it
		metal (* steel (family (hash (+ (* (:x cell) 5.71) (* (:y cell) 17.9) (* kind 3.0) 13.0))) paint
			(tarnish (:xy marks) foot kind) (mix (+ 0.65 (* 0.35 (:z bump))) 1.0 pane)
			(- 1.0 (* frame_dark pane (min in_u in_v))) (mix 1.0 shiny_dark shiny))
		;the seams, so wide a metre, fading as a pixel grows past them
		edge (min (* (min (:x f) (- 1.0 (:x f))) (:x size)) (* (min (:y f) (- 1.0 (:y f))) (:y size)))
		seam (* (- 1.0 (ease (- seam_wide foot) (+ seam_wide foot) edge)) (- 1.0 (ease seam_wide (* 4.0 seam_wide) foot)))
		tint (* (+ 0.82 (* 0.28 h)) (mix (mix 0.92 1.0 on_face) 0.78 on_floor) (- 1.0 (* 0.55 seam)))
		polish (mix (+ dull_polish (* 0.06 h2)) shiny_mirror shiny)
		bounce (reflect (- to_eye) nb) out (leaves place bounce ring_radius half_wide band)
		;the sky in it where its way sees out, the sun's glint, else the
		;station, its dark metal
		;the bounce turned to the sky
		sky_way (+ (* sky_x (:x bounce)) (* sky_y (:y bounce)) (* sky_z (:z bounce)))
		seen (+ (* (sky-in sky_way sky_pixels) (* 1.3 out)) (* sun_light (* lit out 6.0 (pow (max (dot bounce sun_here) 0.0) 200.0)))
			(* steel (* (- 1.0 out) 0.06)))
		;the world in the metal, less of it far off, where a glancing look
		;at the face would be all stars and shimmer
		glance (* (pow (- 1.0 face) 5.0) (- 1.0 (ease 400.0 2500.0 far)))
		;the sun off the lit wall across, on what the sun does not reach, down
		;in the trench: the more the deeper, the wall it comes from facing
		;the sun across the trench
		depth (- (length (:xy place)) ring_radius)
		across (:z place)
		;the trench's lamps on it, and their fittings
		lit_lamps (lamps (:x marks) across depth half_wide nb way up)
		lamp_light (:xyz lit_lamps) fitting (:w lit_lamps)
		;the warning beacons' turning beams, and their lamps
		lit_beacons (beacons (:x marks) across depth half_wide seconds beacons_off nb way up)
		;a lit window, a plate of a wall now and then
		window (* pane (ease (- gu 0.02) gu (min u0 u1)) (ease (- gv 0.02) gv (min v0 v1)))
		;the bounce coming from the lit wall, the one facing the sun, and up it,
		;the more on what faces it, so a plate's bumps show in the shade
		lit_wall (normalize (+ (vec3 0.0 0.0 (- (* 2.0 (clamp (* -1000.0 (:x sun)) 0.0 1.0)) 1.0)) (* up 0.6)))
		bounced (* (- 1.0 lit) (ease 0.5 6.0 depth) (abs (:x sun)) 0.22 (+ 0.1 (* 1.4 (max (dot nb lit_wall) 0.0))))
		;the fill of what is all round, more from the opening above than from
		;the trench below, as much on a plain wall as it was
		shade_fill (* (vec3 0.06 0.063 0.075) (+ 0.2 (* 0.8 (+ 1.0 (dot nb up)))))
		light (+ (* sun_light (+ (* lit (max (dot nb sun_here) 0.0)) bounced)) (* pillars_light (* 0.5 (max (dot nb pillars_at) 0.0)))
			shade_fill lamp_light (:xyz lit_beacons)
			(bolt_light bolt0 hue0 place nb) (bolt_light bolt1 hue1 place nb) (bolt_light bolt2 hue2 place nb) (bolt_light bolt3 hue3 place nb)
			(bolt_light bolt4 hue4 place nb) (bolt_light bolt5 hue5 place nb) (bolt_light bolt6 hue6 place nb) (bolt_light bolt7 hue7 place nb))
		;the sky in the metal, less in the trench than on the face
		colour (+ (* metal tint light) (* seen (+ (* polish 0.6 (- 1.0 plain)) (* glance 0.35 (mix dull_glance 1.0 shiny))) (- 1.0 seam)
			(mix trench_shine 1.0 on_face))))
	;a polished plate down in the trench sees the wall across where it does
	;not see out
	(when (and (> shiny 0.01) (< out 0.99) (> depth 0.5))
		(setq colour (+ colour (* (wall-across place bounce way up sun_here (:x marks) depth)
			(* (- 1.0 out) polish 0.6 (- 1.0 plain) (- 1.0 seam) trench_shine)))))
	(if (< (abs (- kind 3.0)) 0.5) (setq colour (* dark light 4.0)))
	;a target's bands, glowing on its sides, as many as the hits it has
	;left, evenly up its height: its kind 4 and the hits, its height in
	;thousandths after; a green one's the same from its kind 20, green
	(defq green (clamp (- kind 19.0) 0.0 1.0) marks_kind (- kind (* 16.0 green))
		marked_left (floor (- marks_kind 3.999)) marked_high (max (* (fract (- marks_kind 3.999)) 1000.0) 1.0)
		marked_n (max marked_left 1.0) marked_rise (- depth)
		marked_mid (* (+ (floor (* (/ marked_rise marked_high) marked_n)) 0.5) (/ marked_high marked_n))
		marked (* (clamp (- marks_kind 3.0) 0.0 1.0) (clamp marked_left 0.0 1.0)
			(- 1.0 (ease (- target_half 0.15) target_half (abs (- marked_rise marked_mid))))
			(- 1.0 (abs (dot n up)))))
	(setq colour (mix colour (* (mix target_colour green_colour green) (* target_bright (+ 0.75 (* 0.25 (sin (* seconds target_beat)))))) marked))
	;the lamps' fittings and the windows glow of themselves
	(setq colour (mix (mix (mix colour (* window_colour (+ 0.6 (* 0.4 h2))) window) (* lamp_colour 1.4) fitting)
		(* beacon_colour 1.6) (:w lit_beacons)))
	(vec4 (min (* colour (- 1.0 (ease (:x fade) (:y fade) far))) (vec3 1.0)) 1.0))
