;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the station, a pixel shader for ./station_vertex.shader and the
; parts of ./station.inc. Bright, clean and pristine, nothing weathers in
; space: its hull in panels laid in metres by each corner's mark, how far
; along and round, as Trench's station's are, each one of the sixteen
; designs of the sheet ./bake_hull.lisp makes, unworn, mirrored or not
; by its hash: its bevelled edge, recesses, bosses, vents, bolts, pipes
; and hatches bending the face every light sees, the way along it the
; mesh's, the seams between them fine, fading as they come finer than a
; pixel. Bare metal, clean, each panel of a family of the steel's
; colour, none a mirror, which in its shade shows the sky through it, a
; hole; or, a part painted, as the spokes are, gloss white under a clear
; coat,
; lib/gpu/shaders/paint.shader, as a car's and a mech's, with no flakes
; of metal in it, said with its draw. Of its kind: plain hull; the
; ring's side walls, a port window in each panel, a panel to a deck,
; most lit warm within, a dark one's glass the world mirrored; a solar
; wing, dark blue cells in a silver grid, glassy; a dock's mouth, dark,
; lit round its rim; a gun, gloss white under a clear coat, a warning
; stripe of black and yellow checks down its length, its end faces its
; lens, black; the bulkhead warning livery, gloss red under the coat; an
; engine's plasma, white hot at its tip, blue to its foot, as bright as
; the engines burn; gloss white, a stripe on the red; and a ship's name plate,
; plain hull, its name on it raised, in gloss white, ./names.inc. The
; world is mirrored in those and the coat alone. Lit as all that is
; built is, ./hull.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hull.shader")
(import "lib/gpu/shaders/sdf.shader")
(import "lib/gpu/shaders/paint.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/fleet/kinds.inc")

;the way to the sun, the planet's middle, radii, from where the world
;starts, the station, and the eye, metres; the planet's radius, metres,
;and how wide a pixel is at a distance of 1
(definput :vec3 sun planet_mid eye)
(definput :float planet_size pixel)
;the planet as the sky shader has it: its pole, the way out at its
;longitude 0, the clock of its weather, its three great storms, and the
;sizes of its maps and the sky's, pixels
(definput :vec3 pole meridian)
;its air's colours, a high sun's and a low one's, black if it has none
(definput :vec3 air_blue air_red)
(definput :float cloud_clock)
(definput :vec4 storm0 storm1 storm2)
(definput :vec2 sky_pixels planet_pixels cloud_pixels)
;the shots' lights, the nearest eight, lib/gpu/lights.inc, and are any on
(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
(definput :float lights_on)
;the sun's map: is it on, how many pixels across, and how much nearer
;the sun a place may be found than it is; the close map's, its pixels
;across 0 if it is not read
(definput :float sun_on sun_texels sun_bias close_texels close_bias)
;is the part painted, 1, or bare metal, 0
(definput :float painted)
;how hard a ship's engines burn, its plasma's brightness, 0 cold
(definput :float engine)
;the beat of a generator that can be shot down now, 0 to 1
(definput :float ready_pulse)

;the sheet of the panels' designs, four by four: the slopes across and
;down, 1/2 flat, and how open
(deftexture hull_bump :mip)

;a ship's name, ./names.inc: its letters' cells of the sheet, -1 none,
;where along it their middles are, metres, how many metres a cell of the
;sheet is, how long it is, and where along the plate its middle is
(definput :vec4 name0 name1 name2 name_at0 name_at1 name_at2)
(definput :float name_cell name_long name_mid)

;the sheet of the letters, each blurred, white where it is
(deftexture name_sheet :mip)

(defvarying :vec3 place facing marks sun_at close_at way)

;a panel of the hull and of a wall, metres along and round, along a
;whole number to a section of the ring at its middle, 36 and 54, two and
;three to a bay of its wreck, round a hull panel ./station.inc's
;+hull_round, a wall's half a storey of it, ./section.inc; a seam's half
;width, a bevel's, how far it tilts the face, and how far a full slope of
;the sheet bends it; the steel, the paint's white, the panels'
;polish; the light of the sun; the designs across the sheet; a port
;window's radius, its frame's width round it, how far the frame tilts
;the face, the share of them lit and their light;
;a solar cell, metres, its colour and its grid's; a dock's dark and its
;rim's lights; a gun's warning stripe, how wide round it, where round it
;its top is, (turret-slab), its checks' size, metres, and their two colours; the light inside a hull of its
;screens, its strips and what they light
(defconst hull_panel (vec2 "5.817764" 4.0) wall_panel (vec2 "3.87851" 8.5) seam_half 0.04 bevel_wide 0.12 bevel_tilt 0.6
	bump_bend 2.4 steel (vec3 0.42 0.44 0.47) white (vec3 0.88 0.89 0.9)
	dull_polish 0.1 sunlight (vec3 1.5 1.455 1.38) designs 4.0
	port 0.9 port_frame 0.22 port_tilt 0.9 port_lit 0.8 port_light (vec3 1.0 0.84 0.58)
	cell 2.0 cell_colour (vec3 0.04 0.07 0.2) grid_colour (vec3 0.75 0.77 0.8)
	dock_dark (vec3 0.05 0.05 0.06) dock_light (vec3 0.3 0.9 1.0)
	stripe_wide 0.6 stripe_at 0.9 check 0.3 check_dark (vec3 0.04 0.04 0.04) check_light (vec3 0.95 0.72 0.08)
	warning_red (vec3 0.62 0.035 0.03)
	cell_light (vec3 0.25 1.0 0.72) leaf_green (vec3 0.09 0.3 0.05)
	screen_light (vec3 0.3 0.75 1.0) strip_light (vec3 1.0 0.96 0.88) room_light (vec3 0.62 0.58 0.51) inner_white (vec3 0.56 0.56 0.55)
	shield_light (vec3 1.0 0.08 0.8) ready_light (vec3 1.0 0.8 0.96)
	plasma_blue (vec3 0.25 0.5 1.0) plasma_white (vec3 1.0 1.0 1.0) plasma_bright 2.2
	;the sheet of the letters: its cells across and down and their pixels,
	;how much its white changes a pixel at a letter's edge, by its blur,
	;and how far a letter's raised edge tilts the face
	name_cols 8.0 name_rows 5.0 name_pixels 128.0 name_edge 0.133 name_tilt 0.8)

;how much of a line of a half width is seen at a distance e from it,
;where a pixel is foot wide: gone as it comes finer than a pixel, faded
;to its share of the pixel
(defun line_seen :float (:float e half foot)
	(* (- 1.0 (ease (- half foot) (+ half foot) e)) (min 1.0 (/ half (max foot 0.0001)))))

;how much of a layer of a size is kept where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun layer_keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;the slope of a bevel down to an edge, e how far from it, 1 at the edge
;and none past the bevel
(defun bevel :float (:float e)
	(- 1.0 (ease 0.0 bevel_wide e)))

;a panel's family of colour, of a number 0 to 1: the steel, bluer,
;warmer, darker or lighter, as Trench's
(defun family :vec3 (:float x)
	(if (< x 0.45) (return (vec3 1.0)))
	(if (< x 0.65) (return (vec3 0.94 0.98 1.06)))
	(if (< x 0.8) (return (vec3 1.05 1.0 0.94)))
	(if (< x 0.92) (return (vec3 0.78 0.79 0.82)))
	(vec3 1.15 1.15 1.16))

;how white the sheet is at a place of the cell of a letter, along it and
;up, metres, its middle at, a cell wide metres: none off the cell
(defun name_letter :float (:float u v k at wide)
	(if (< k 0.0) (return 0.0))
	(defq x (+ (/ (- u at) wide) 0.5) y (- 0.5 (/ v wide)))
	(if (or (< x 0.0) (> x 1.0)) (return 0.0))
	(if (or (< y 0.0) (> y 1.0)) (return 0.0))
	(:x (texture name_sheet (/ (+ (vec2 (mod k name_cols) (floor (/ k name_cols))) (vec2 x y)) (vec2 name_cols name_rows)))))

;of four letters of the name, the most of them
(defun name_four :float (:float u v :vec4 ks ats)
	(max (max (name_letter u v (:x ks) (:x ats) name_cell) (name_letter u v (:y ks) (:y ats) name_cell))
		(max (name_letter u v (:z ks) (:z ats) name_cell) (name_letter u v (:w ks) (:w ats) name_cell))))

;how white the sheet is at a place of the name, along it and up, metres
(defun name_white :float (:float u v)
	(max (name_four u v name0 name_at0) (max (name_four u v name1 name_at1) (name_four u v name2 name_at2))))

(defun main :vec4 (:vec2 frag)
	;its kind, and a quarter over it if its ports are out, a piece of the
	;ring's wreck broken off, ./section_vertex.shader
	(defq along (:x marks) round (:y marks) kind (floor (+ (:z marks) 0.5)) ports_on (if (> (abs (- (:z marks) kind)) 0.1) 0.0 1.0)
		flat (normalize facing) view (normalize (- eye place))
		;how wide a pixel is on the face here
		foot (/ (* (length (- eye place)) pixel) (max (abs (dot view flat)) 0.15))
		;the panels of a kind: a wall's a panel to a deck, a window in each
		on_wall (- 1.0 (ease 0.5 0.6 (abs (- kind (float +face_windows)))))
		size (mix hull_panel wall_panel on_wall)
		at (/ (vec2 along round) size) cell_at (floor at) f (fract at)
		;how far from each edge, along and round, metres
		u0 (* (:x f) (:x size)) u1 (* (- 1.0 (:x f)) (:x size))
		v0 (* (:y f) (:y size)) v1 (* (- 1.0 (:y f)) (:y size))
		edge (min (min u0 u1) (min v0 v1))
		seam (line_seen edge seam_half foot)
		pick (hash (+ (* (:x cell_at) 17.31) (* (:y cell_at) 61.7) (* kind 5.3)))
		;its design of the sheet, mirrored or not, and its slopes
		design (floor (* 16.0 (hash (+ (* (:x cell_at) 3.17) (* (:y cell_at) 51.3) (* kind 11.0) 7.0))))
		flip_u (floor (* 2.0 (hash (+ (* (:x cell_at) 1.91) (* (:y cell_at) 23.7) 2.0))))
		flip_v (floor (* 2.0 (hash (+ (* (:x cell_at) 8.37) (* (:y cell_at) 4.19) 9.0))))
		sheet (/ (+ (vec2 (mod design designs) (floor (/ design designs)))
			(vec2 (mix (:x f) (- 1.0 (:x f)) flip_u) (mix (:y f) (- 1.0 (:y f)) flip_v))) designs)
		bump (texture hull_bump sheet)
		;a port window in the middle of a wall's panel, how far from its
		;middle, and none of the design round it
		from_port (length (* (- f (vec2 0.5 0.5)) size))
		in_port (* on_wall (- 1.0 (ease port (+ port 0.02) from_port)))
		near_port (* on_wall (- 1.0 (ease (+ port port_frame) (+ port port_frame 0.6) from_port)))
		sheet_slope (* (- (:xy bump) (vec2 0.5 0.5)) (* 2.0 bump_bend) (vec2 (- 1.0 (* 2.0 flip_u)) (- 1.0 (* 2.0 flip_v)))
			(- 1.0 near_port))
		;its frame, a ring sloping up from the panel and down to the glass
		ring_t (/ (- from_port port) port_frame)
		ring (if (and (> ring_t 0.0) (< ring_t 1.0)) (* port_tilt on_wall (layer_keep port_frame foot) (cos (* 3.1416 ring_t))) 0.0)
		ring_slope (* ring (/ (- f (vec2 0.5 0.5)) (max (* from_port (vec2 (/ 1.0 (:x size)) (/ 1.0 (:y size)))) (vec2 0.0001))))
		edge_slope (* bevel_tilt (layer_keep bevel_wide foot) (vec2 (- (bevel u0) (bevel u1)) (- (bevel v0) (bevel v1))))
		slope (* (+ sheet_slope edge_slope ring_slope) (layer_keep 0.5 foot))
		;the face bent by them, across along its way and round
		hand (if (> (length way) 1.5) -1.0 1.0)
		tu (normalize (- way (* flat (dot way flat)))) tv (* (cross flat tu) hand)
		n (normalize (- flat (+ (* tu (:x slope)) (* tv (:y slope)))))
		;bare metal, of its family, far off, as a panel comes to a few
		;pixels, their mean so they do not speckle; or painted white, a touch
		;its own a panel; darker in the hollows of its design; none of the
		;world mirrored in it
		open (mix (+ 0.75 (* 0.25 (:z bump))) 1.0 near_port)
		far_off (ease (* 0.1 (:y size)) (* 0.5 (:y size)) foot)
		metal (* steel (mix (family (hash (+ (* (:x cell_at) 5.71) (* (:y cell_at) 17.9) (* kind 3.0) 13.0))) (vec3 0.99 0.99 1.0) far_off))
		base (* (mix metal (* white (+ 0.97 (* 0.03 pick))) painted) open)
		shine (* (- 1.0 painted) (+ dull_polish (* 0.06 pick))) glow (vec3 0.0) coat painted mirrored 0.0)
	(cond
		((kind-to kind +face_windows)
			;a port window: dark glass, most lit within, far off a band of
			;their mean light; one whose light is off the world mirrored in it
			(defq lit (* ports_on (if (< (hash (+ (* (:x cell_at) 7.31) (* (:y cell_at) 91.7) 3.0)) port_lit) 1.0 0.15))
				lit_in (* in_port lit) far (* on_wall ports_on (- 1.0 (min 1.0 (/ port (max foot 0.0001))))))
			(setq glow (* port_light (+ (* lit_in 0.9) (* far 0.12 port_lit)))
				base (mix base (vec3 0.06 0.07 0.09) in_port) shine (mix shine 0.6 in_port) coat (* coat (- 1.0 in_port))
				mirrored (* in_port (- 1.0 lit))))
		((kind-to kind +face_solar)
			;a solar wing: dark blue cells, a silver grid between them, glassy
			(defq g (fract (vec2 (/ along cell) (/ round cell)))
				grid (line_seen (* cell (min (min (:x g) (- 1.0 (:x g))) (min (:y g) (- 1.0 (:y g))))) 0.06 foot))
			(setq base (mix cell_colour grid_colour (max grid (* 0.5 seam))) shine (mix 0.55 0.2 grid) seam 0.0 coat 0.0 n flat
				mirrored 1.0))
		((kind-to kind +face_dock)
			;a dock's mouth: dark, its rim lit
			(setq base dock_dark shine 0.05 seam 0.0 coat 0.0 n flat
				glow (* dock_light (line_seen (abs (- (fract (/ round 10.0)) 0.5)) 0.06 (/ foot 10.0))
					(line_seen (min along (- 40.0 along)) 1.0 foot))))
		((kind-to kind +face_gun)
			;a gun: gloss white under its coat, and a warning stripe down the top
			;of it, black and yellow checks, far off their mean
			(defq checks (mod (+ (floor (/ along check)) (floor (/ round check))) 2.0)
				hazard (mix (mix check_dark check_light checks) (* (+ check_dark check_light) 0.5) (ease (* check 0.3) check foot))
				in_stripe (if (< (abs (- round stripe_at)) (* stripe_wide 0.5)) 1.0 0.0))
			(setq base (mix white hazard in_stripe) shine 0.0 seam 0.0 coat 1.0 n flat))
		((kind-to kind +face_lens)
			;a gun's lens, its end faces: black
			(setq base check_dark shine 0.0 seam 0.0 coat 0.0 n flat))
		((kind-to kind +face_red)
			;the bulkhead warning livery: gloss red under its coat
			(setq base warning_red shine 0.0 seam 0.0 coat 1.0 n flat))
		((kind-to kind +face_plasma)
			;an engine's plasma: white hot at its tip, blue to its foot, its
			;own light as bright as the engines burn
			(defq heat (min (max along 0.0) 1.0))
			(setq base (vec3 0.0) shine 0.0 seam 0.0 coat 0.0 n flat
				glow (* engine plasma_bright (mix plasma_blue plasma_white (* heat heat)))))
		((kind-to kind +face_white)
			;gloss white under its coat, a stripe on the red
			(setq base white shine 0.0 seam 0.0 coat 1.0 n flat))
		((kind-to kind +face_name)
			;a name plate: the hull, its name on it, gloss white, flat on top
			;and its edges raised, bevelled as the sheet slopes: the way along
			;that reads left to right from outside, where along the name and up
			;it this is, metres, a pixel of the sheet, metres, and how white it
			;is here and a pixel on each way
			(defq read (if (> (dot (cross tv flat) tu) 0.0) 1.0 -1.0)
				nu (+ (* name_long 0.5) (* read (- along name_mid))) texel (/ name_cell name_pixels)
				w0 (name_white nu round) wu (name_white (+ nu texel) round) wv (name_white nu (+ round texel))
				;crisp at its edge, half white, however near, soft as far
				blur (clamp (* name_edge 0.5 (/ foot texel)) 0.02 0.5)
				letter (ease (- 0.5 blur) (+ 0.5 blur) w0)
				tilt (* (/ name_tilt name_edge) (layer_keep (* texel 8.0) foot)))
			(setq base (mix base white letter) shine (* shine (- 1.0 letter)) seam (* seam (- 1.0 letter)) coat letter
				n (normalize (- (mix n flat letter) (* (+ (* tu (* read (- wu w0))) (* tv (- wv w0))) tilt)))))
		((kind-from kind +face_shield)
			;a shield's generator, ./shield.inc: magenta, of its own light,
			;whiter toward the middle of it as it is seen, thin bands up it;
			;dull while it can not be shot down, pale and beating once it can
			(defq mid (abs (dot view flat)) band (mix (abs (sin (* 14.0 round))) 0.6 (ease 0.05 0.25 foot)))
			(setq base (vec3 0.1 0.0 0.08) shine 0.0 seam 0.0 coat 0.0 n flat
				glow (if (kind-from kind +face_ready) (* ready_light (+ 0.75 (* 0.5 band)) (+ 0.5 (* 1.1 ready_pulse)))
					(* (+ (* shield_light (+ 0.75 (* 0.5 band))) (* (vec3 0.3) mid mid mid mid)) 0.28))))
		((kind-from kind +face_canopy)
			;a fighter's canopy: dark glass, the world mirrored in it
			(setq base (vec3 0.02 0.03 0.04) shine 0.6 seam 0.0 coat 0.0 n flat mirrored 1.0))
		((kind-from kind +face_squad)
			;its squad's colour, round which of them, under its coat
			(setq base (cond ((kind-to round +squad_white) white) ((kind-to round +squad_black) (vec3 0.012)) ((kind-to round +squad_red) warning_red)
					((kind-to round +squad_blue) (vec3 0.03 0.12 0.6)) ((kind-to round +squad_yellow) (vec3 0.85 0.55 0.02)) (:t (vec3 0.03 0.4 0.08)))
				shine 0.0 seam 0.0 coat 1.0 n flat))
		(:t
			;inside a hull, ./fittings.inc, lit by its strips while its power
			;is on: a screen, lines of its figures, and a strip, which shine;
			;gloss white, bare steel, red and black; an energy cell of its own
			;light, bands of it, whatever its ship's power is
			(defq line (hash (+ (* (floor (/ along 0.09)) 7.13) (* (floor (/ round 0.055)) 31.7)))
				figures (mix (if (> line 0.55) 1.0 0.15) 0.5 (ease 0.03 0.09 foot)))
			(setq base (cond ((kind-to kind +face_strip) (vec3 0.03)) ((kind-to kind +face_white_leaf) inner_white) ((kind-to kind +face_steel) steel) ((kind-to kind +face_red_leaf) warning_red) ((kind-from kind +face_green) leaf_green) (:t check_dark))
				glow (if (is-kind kind +face_cell) (* cell_light (mix (+ 0.6 (* 0.4 (abs (- (* 2.0 (fract (/ round 0.22))) 1.0)))) 0.8 (ease 0.05 0.2 foot))) (* ports_on (cond ((kind-to kind +face_screen) (* screen_light figures)) ((kind-to kind +face_strip) strip_light) (:t (* base room_light)))))
				shine 0.1 seam 0.0 coat 0.0 n flat)))
	;what the world, the planet and the sky, shows mirrored here, off the
	;flat face so it holds still: in a dark port's glass, a solar wing's
	;cells and the coat
	(defq seen (if (or (> mirrored 0.0) (> coat 0.0)) (hull_mirror flat place eye planet_mid planet_size sun pole meridian
				sky_pixels planet_pixels cloud_pixels cloud_clock storm0 storm1 storm2 air_blue air_red) (vec3 0.0))
		;the paint lit at three quarters of it, the coat over it the rest, as
		;a car's
		coloured (* base (- 1.0 (* 0.5 seam)) (mix 1.0 0.75 coat))
		;the clear coat over the paint: the world in it, more edge on, the
		;sun's glint off the bent face and the paint's glow round it, as
		;much as the sun reaches it
		sunny (hull_sun flat place sun_at close_at sun planet_mid planet_size sun_on sun_texels sun_bias close_texels close_bias)
		toward (max (dot (reflect (- 0.0 view) n) sun) 0.0)
		mirrors (coat-edge (abs (dot view flat)))
		coated (coat-seen coloured sunlight seen place mirrors toward sunny 0.0))
	(setq coated (* coated coat (- 1.0 seam)))
	(defq colour (+ (hull_light coloured n (* shine (- 1.0 seam)) place sun planet_mid eye planet_size
				sunny (* seen mirrored)
				(if (> lights_on 0.0) (hull_shots place n light0 light1 light2 light3 light4 light5 light6 light7
					hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7) (vec3 0.0)))
			glow coated))
	(vec4 (min colour (vec3 1.0)) 1.0))
