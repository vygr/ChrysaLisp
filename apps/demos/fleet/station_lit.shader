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
; colour, now and then one polished to a mirror; or, a part painted, as
; the spokes are, gloss white under a clear coat,
; lib/gpu/shaders/paint.shader, as a car's and a mech's, with no flakes
; of metal in it, said with its draw. Of its kind: plain hull; the
; ring's side walls, a port window in each panel, a panel to a deck,
; most lit warm within; a solar wing, dark blue cells in a silver grid,
; glassy; a dock's mouth, dark, lit round its rim. Lit as all that is
; built is, ./hull.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hull.shader")
(import "lib/gpu/shaders/sdf.shader")
(import "lib/gpu/shaders/paint.shader")

;the way to the sun, the planet's middle, radii, from where the world
;starts, the station, and the eye, metres; the planet's radius, metres,
;and how wide a pixel is at a distance of 1
(definput :vec3 sun planet_mid eye)
(definput :float planet_size pixel)
;the planet as the sky shader has it: its pole, the way out at its
;longitude 0, the clock of its weather, its three great storms, and the
;sizes of its maps and the sky's, pixels
(definput :vec3 pole meridian)
(definput :float cloud_clock)
(definput :vec4 storm0 storm1 storm2)
(definput :vec2 sky_pixels planet_pixels cloud_pixels)
;the shots' lights, the nearest eight, lib/gpu/lights.inc, and are any on
(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
(definput :float lights_on)
;the sun's map: is it on, how many pixels across, and how much nearer
;the sun a place may be found than it is
(definput :float sun_on sun_texels sun_bias)
;is the part painted, 1, or bare metal, 0
(definput :float painted)

;the sheet of the panels' designs, four by four: the slopes across and
;down, 1/2 flat, and how open
(deftexture hull_bump :mip)

(defvarying :vec3 place facing marks sun_at way)

;a panel of the hull and of a wall, metres along and round, along a
;whole number to a section of the ring at its middle, 36 and 54, two and
;three to a bay of its wreck, round a hull panel ./station.inc's
;+hull_round, a wall's half a storey of it, ./section.inc; a seam's half
;width, a bevel's, how far it tilts the face, and how far a full slope of
;the sheet bends it; the steel, the paint's white, the share of the
;panels polished, how dark under what they mirror and the dull ones'
;polish; the light of the sun; the designs across the sheet; a port
;window's radius, its frame's width round it, how far the frame tilts
;the face, the share of them lit and their light;
;a solar cell, metres, its colour and its grid's; a dock's dark and its
;rim's lights
(defconst hull_panel (vec2 "5.817764" 4.0) wall_panel (vec2 "3.87851" 8.5) seam_half 0.04 bevel_wide 0.12 bevel_tilt 0.6
	bump_bend 2.4 steel (vec3 0.42 0.44 0.47) white (vec3 0.88 0.89 0.9)
	polished_share 0.0625 polished_dark 0.45 dull_polish 0.1 sunlight (vec3 1.5 1.455 1.38) designs 4.0
	port 0.9 port_frame 0.22 port_tilt 0.9 port_lit 0.8 port_light (vec3 1.0 0.84 0.58)
	cell 2.0 cell_colour (vec3 0.04 0.07 0.2) grid_colour (vec3 0.75 0.77 0.8)
	dock_dark (vec3 0.05 0.05 0.06) dock_light (vec3 0.3 0.9 1.0))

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

(defun main :vec4 (:vec2 frag)
	;its kind, and a quarter over it if its ports are out, a piece of the
	;ring's wreck broken off, ./section_vertex.shader
	(defq along (:x marks) round (:y marks) kind (floor (+ (:z marks) 0.5)) ports_on (if (> (abs (- (:z marks) kind)) 0.1) 0.0 1.0)
		flat (normalize facing) view (normalize (- eye place))
		;how wide a pixel is on the face here
		foot (/ (* (length (- eye place)) pixel) (max (abs (dot view flat)) 0.15))
		;the panels of a kind: a wall's a panel to a deck, a window in each
		on_wall (- 1.0 (ease 0.5 0.6 (abs (- kind 1.0))))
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
		;bare metal, of its family, one in a few polished, far off, as a
		;panel comes to a few pixels, their mean so they do not speckle; or painted white, a touch its own a
		;panel; darker in the hollows of its design
		open (mix (+ 0.75 (* 0.25 (:z bump))) 1.0 near_port)
		far_off (ease (* 0.1 (:y size)) (* 0.5 (:y size)) foot)
		polished (* (- 1.0 painted) (mix (if (< pick polished_share) 1.0 0.0) polished_share far_off))
		metal (* steel (mix (family (hash (+ (* (:x cell_at) 5.71) (* (:y cell_at) 17.9) (* kind 3.0) 13.0))) (vec3 0.99 0.99 1.0) far_off)
			(mix 1.0 polished_dark polished))
		base (* (mix metal (* white (+ 0.97 (* 0.03 pick))) painted) open)
		shine (* (- 1.0 painted) (mix (+ dull_polish (* 0.06 pick)) 0.9 polished)) glow (vec3 0.0) coat painted)
	(cond
		((< kind 1.5)
			;a port window: dark glass, most lit within, far off a band of
			;their mean light
			(defq lit_in (* in_port ports_on (if (< (hash (+ (* (:x cell_at) 7.31) (* (:y cell_at) 91.7) 3.0)) port_lit) 1.0 0.15))
				far (* on_wall ports_on (- 1.0 (min 1.0 (/ port (max foot 0.0001))))))
			(setq glow (* port_light (+ (* lit_in 0.9) (* far 0.12 port_lit)))
				base (mix base (vec3 0.06 0.07 0.09) in_port) shine (mix shine 0.6 in_port) coat (* coat (- 1.0 in_port))))
		((< kind 2.5)
			;a solar wing: dark blue cells, a silver grid between them, glassy
			(defq g (fract (vec2 (/ along cell) (/ round cell)))
				grid (line_seen (* cell (min (min (:x g) (- 1.0 (:x g))) (min (:y g) (- 1.0 (:y g))))) 0.06 foot))
			(setq base (mix cell_colour grid_colour (max grid (* 0.5 seam))) shine (mix 0.55 0.2 grid) seam 0.0 coat 0.0 n flat))
		(:t
			;a dock's mouth: dark, its rim lit
			(setq base dock_dark shine 0.05 seam 0.0 coat 0.0 n flat
				glow (* dock_light (line_seen (abs (- (fract (/ round 10.0)) 0.5)) 0.06 (/ foot 10.0))
					(line_seen (min along (- 40.0 along)) 1.0 foot)))))
	;what the world, the planet and the sky, shows mirrored here, off the
	;flat face so it holds still
	(defq seen (if (or (> shine 0.12) (> coat 0.0)) (hull_mirror flat place eye planet_mid planet_size sun pole meridian
				sky_pixels planet_pixels cloud_pixels cloud_clock storm0 storm1 storm2) (vec3 0.0))
		;the paint lit at three quarters of it, the coat over it the rest, as
		;a car's
		coloured (* base (- 1.0 (* 0.5 seam)) (mix 1.0 0.75 coat))
		;the clear coat over the paint: the world in it, more edge on, the
		;sun's glint off the bent face and the paint's glow round it
		glinted (hull_sun flat place sun_at sun planet_mid planet_size sun_on sun_texels sun_bias)
		toward (max (dot (reflect (- 0.0 view) n) sun) 0.0)
		mirrors (coat-edge (abs (dot view flat)))
		coated (coat-seen coloured sunlight seen place mirrors toward glinted 0.0))
	(setq coated (* coated coat (- 1.0 seam)))
	(defq colour (+ (hull_light coloured flat n (* shine (- 1.0 seam)) place sun_at sun planet_mid eye planet_size
				sun_on sun_texels sun_bias seen
				(if (> lights_on 0.0) (hull_shots place n light0 light1 light2 light3 light4 light5 light6 light7
					hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7) (vec3 0.0)))
			glow coated))
	(vec4 (min colour (vec3 1.0)) 1.0))
