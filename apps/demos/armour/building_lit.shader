;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's buildings, a pixel shader. It goes with
; building_vertex.shader, its corners as buildings.inc makes them.
;
; Near, a building as one object or its parts: each wall's material by
; where it is, brick laid in courses, an office's panels, flats' render,
; a shed's cladding, a ruin's concrete; a window's glass with its frame and bars drawn on it,
; lit by night as far off; a door, its frame and its glass; the trim, the
; metal, the railings, a shop's sign and its awning; and a tree's bark
; and its leaves, trees.inc, in clumps of their own shade, the light
; broken through them.
;
; A wall's marks are how many bays along it is and storeys up, so each
; bay of each storey is a cell and its window drawn in it, by its kind:
; a glass tower's glass from floor to floor with its mullions and the
; slab's band, an office's ribbon of glass, brick's sash windows, flats'
; pairs of windows with a balcony's band, a shed's cladding in ribs and
; a ruin's bare concrete and its holes. Offices and shops have a shop
; front the height of their ground floor. Glass shows the sky by the way
; it looks, the more the flatter it is seen. A roof is concrete.
;
; By night some windows are lit, by a hash of which they are, the
; building's and its cell's; and a shop front most of all. Every edge is
; drawn as much as it covers of the pixel, faded to the cell's mean as
; the pixel grows, so none shimmers far off. Lit as the ground is, and
; into the haze.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "apps/demos/armour/ground_paint.shader")
(import "apps/demos/armour/shade.shader")
(import "apps/demos/armour/lamps.shader")
(import "lib/gpu/shaders/lights.shader")

;the way the light comes from and its colour, the sky above, the haze and
;the eye; how big a pixel is at a distance of 1; how much it is night;
(definput :vec3 sun daylight above haze eye)
(definput :float pixel night)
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

;whether the building's own lights are on by night, its windows lit and
;its signs aglow, 0 once it is broken, wreck.inc's draws, its glass's sky
;seen in it as ever
(definput :float lights 1.0)


(defvarying :vec3 place facing sun_at near_at close_at)
;where it is as it stood, so a pattern on it moves and turns with it
(defvarying :vec3 stood)
(defvarying :vec4 marks)
(defvarying :float apart far)

;where the haze begins and is whole; the colours of each kind's walls,
;glass and frames; the light of a window lit
(defconst haze_near 1500.0 haze_far 7500.0
	panel (vec3 0.36 0.38 0.40) render (vec3 0.62 0.60 0.56) brick (vec3 0.42 0.22 0.15)
	flats_wall (vec3 0.66 0.64 0.58) cladding (vec3 0.40 0.43 0.42) ruin_wall (vec3 0.38 0.36 0.33)
	roof (vec3 0.30 0.30 0.30) frame (vec3 0.12 0.13 0.14) dark_glass (vec3 0.05 0.07 0.09)
	sill (vec3 0.70 0.68 0.64) warm (vec3 1.0 0.78 0.50) cool (vec3 0.75 0.85 1.0)
	trim_stone (vec3 0.62 0.60 0.56) metal (vec3 0.42 0.44 0.45) mortar (vec3 0.62 0.60 0.55)
	wood (vec3 0.34 0.20 0.11) paint_light (vec3 0.86 0.85 0.82) paint_dark (vec3 0.16 0.17 0.18)
	bark (vec3 0.24 0.19 0.14) leaf_dark (vec3 0.08 0.16 0.05) leaf_light (vec3 0.24 0.34 0.09)
	post_paint (vec3 0.1 0.12 0.11) head_glass (vec3 0.55 0.55 0.5))

(defun span :float (:float x a b foot)
	(defq cover (* (clamp (+ (/ (- x a) foot) 0.5) 0.0 1.0) (clamp (+ (/ (- b x) foot) 0.5) 0.0 1.0)))
	(mix cover (- b a) (clamp (- (* foot 2.0) 1.0) 0.0 1.0)))

;how much of a cell at c is the window from lo to hi, its pixel foot f
(defun pane :float (:vec2 c lo hi f)
	(* (span (:x c) (:x lo) (:x hi) (:x f)) (span (:y c) (:y lo) (:y hi) (:y f))))

;the street at p, painted as the ground is, ground_paint.shader, a pixel
;foot across: which block it is of, and in it which road, junction,
;pavement or the block's own ground, as city.inc lays them
(defun street :vec3 (:vec2 p :float foot)
	(defq bi (clamp (floor (/ (+ (:x p) 640.0) 128.0)) 0.0 9.0) bj (clamp (floor (/ (+ (:y p) 640.0) 128.0)) 0.0 9.0)
		x0 (- (* bi 128.0) 640.0) z0 (- (* bj 128.0) 640.0) u (- (:x p) x0) w (- (:y p) z0)
		lw (map-at bi 0.0) le (map-at (+ bi 1.0) 0.0) ln (map-at bj 1.0) ls (map-at (+ bj 1.0) 1.0)
		x1 (* lw 1.75) x2 (- 128.0 (* le 1.75)) z1 (* ln 1.75) z2 (- 128.0 (* ls 1.75))
		kind (map-at bi (+ bj 2.0)) m (vec3 (:x p) (:y p) 0.0) away 100.0)
	;on a road if not between its block's roads
	(defq on_x (- 1.0 (* (step-of x1 u) (step-of u x2))) on_z (- 1.0 (* (step-of z1 w) (step-of w z2))))
	(cond
		((> (* on_x on_z) 0.5) (setq kind 1.0))
		((> on_x 0.5)
			;a road along z, its middle the block's edge
			(setq kind 0.0 away (min (- w z1) (- z2 w)) m (vec3 (:y p) (- u (* 128.0 (step-of 64.0 u))) (mix lw le (step-of 64.0 u)))))
		((> on_z 0.5)
			(setq kind 0.0 away (min (- u x1) (- x2 u)) m (vec3 (:x p) (- w (* 128.0 (step-of 64.0 w))) (mix ln ls (step-of 64.0 w)))))
		((< (min (min (- u x1) (- x2 u)) (min (- w z1) (- z2 w))) 4.0) (setq kind 3.0)))
	(ground-colour kind m away foot))

;what glass at n at p shows, seen along d, from so far: above the
;horizon the sky, the haze low down, a little of the day's light, the
;flatter the more; below it the street it looks down on, painted, lit by
;the day and the sky, into the haze as far as the eye and it are
(defun sky-in :vec3 (:vec3 d n p :float dist)
	(defq r (- d (* (* 2.0 (dot d n)) n)) up (clamp (* (:y r) 2.5) 0.0 1.0)
		down (clamp (* (+ (:y r) 0.02) -50.0) 0.0 1.0) shine (* (max (dot r sun) 0.0) (max (dot r sun) 0.0))
		sky (+ (mix haze above up) (* daylight (* 0.3 (* shine shine)))) seen sky)
	(when (< (:y r) -0.02)
		;where the look meets the ground, found again from its height there
		(defq t (/ (- 0.0 (:y p)) (:y r)) hit (+ (:xz p) (* (:xz r) t)))
		(setq t (/ (- (ground-y hit waves) (:y p)) (:y r)) hit (+ (:xz p) (* (:xz r) t)))
		(setq t (/ (- (ground-y hit waves) (:y p)) (:y r)) hit (+ (:xz p) (* (:xz r) t)))
		(defq grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
			lit (+ (* daylight (* 0.9 (max (:y sun) 0.0))) (* grey 0.7) (vec3 0.04)))
		(setq seen (mix sky (mix (* (street hit (* pixel (+ dist t))) lit) haze (ease haze_near haze_far (+ dist t))) down)))
	seen)

;how much of a pixel the lines every period along x are, so wide, its
;foot wide
(defun lines :float (:float x period wide foot)
	(defq d (* (- (abs (- (fract (/ x period)) 0.5)) 0.5) period))
	(defq cover (clamp (+ (/ (- (* wide 0.5) (abs d)) foot) 0.5) 0.0 1.0))
	(mix cover (/ wide period) (clamp (- (/ foot wide) 1.0) 0.0 1.0)))

;a window's glass at p on it, 0 to 1 over it, its frame, its bars by kind,
;how much a frame covers, and the glass's colour; the frame's colour of
;the building
(defun frame-of :float (:vec2 p f :float kind)
	(defq edge (max (- 1.0 (* (span (:x p) 0.05 0.95 (:x f)) (span (:y p) 0.04 0.96 (:y f)))) 0.0) bar 0.0)
	(if (> kind 24.5)
		(if (< kind 25.5) (setq bar (span (:y p) 0.48 0.52 (:y f)))))
	(if (> kind 28.5) (setq bar (span (:x p) 0.48 0.52 (:x f))))
	(max edge bar))

;how much of a pixel the span from a to b covers, at x, its edges each a
;pixel foot wide, faded to how much of the cell it is as the pixel grows
(defun main :vec4 (:vec2 frag)
	(defq kind (:x marks) u (:y marks) v (:z marks) id (:w marks)
		n (normalize facing) d (normalize (- place eye))
		cell (vec2 (fract u) (fract v)) which (vec2 (floor u) (floor v))
		;how lit a window is by night, by which window of which building
		lit (lattice2 (+ which (vec2 (* id 131.0) (* id 71.0))))
		;how much the glass is a mirror: more seen flat
		glance (- 1.0 (abs (dot d n))) mirror (+ 0.4 (* 0.5 (* glance glance)))
		glass (mix dark_glass (sky-in d n place far) mirror)
		colour roof wall panel window 0.0 lamp warm lit_most 0.0 ground_floor 0.0 glow 0.0)
	;a pixel's foot in cells, by the cell's size near its kind's
	(defq foot (vec2 (/ (* pixel far) 3.5) (/ (* pixel far) 3.5)))
	;a near kind's marks are metres, its foot a pixel's
	(if (> kind 16.5) (setq foot (vec2 (* pixel far) (* pixel far))))
	(if (< v 1.0) (setq ground_floor 1.0))
	(cond
		((< kind 10.5) ;a glass tower: glass floor to floor, mullions, a band
			(setq wall frame window (pane cell (vec2 0.04 0.12) (vec2 0.96 0.97) foot) lit_most 0.5)
			(if (> lit 0.55) (setq lamp cool)))
		((< kind 11.5) ;offices: a ribbon of glass, a shop front below
			(setq wall panel window (pane cell (vec2 0.0 0.35) (vec2 1.0 0.9) foot) lit_most 0.45)
			(if (> ground_floor 0.5) (setq wall frame window (pane cell (vec2 0.05 0.0) (vec2 0.95 0.85) foot) lit_most 0.9)))
		((< kind 12.5) ;brick: sash windows, a shop front below
			(setq wall (* brick (+ 0.85 (* 0.3 (fract (* id 7.0))))) window (pane cell (vec2 0.3 0.3) (vec2 0.7 0.85) foot) lit_most 0.4)
			(if (> ground_floor 0.5) (setq window (pane cell (vec2 0.1 0.0) (vec2 0.9 0.8) foot) lit_most 0.85)))
		((< kind 13.5) ;flats: two windows a bay and a balcony's band
			(setq wall (* flats_wall (+ 0.8 (* 0.3 (fract (* id 13.0)))))
				window (max (pane cell (vec2 0.1 0.35) (vec2 0.45 0.85) foot) (pane cell (vec2 0.55 0.2) (vec2 0.9 0.85) foot))
				lit_most 0.5)
			(setq wall (mix wall sill (span (:y cell) 0.0 0.12 (:y foot)))))
		((< kind 14.5) ;a shed: cladding in ribs, a strip of rooflights high up
			(setq wall (* cladding (+ 0.8 (* 0.3 (fract (* id 5.0)))) (- 1.0 (* 0.25 (span (fract (* u 8.0)) 0.0 0.3 (* (:x foot) 8.0)))))
				window (* 0.6 (pane cell (vec2 0.0 0.85) (vec2 1.0 0.93) foot)) lit_most 0.2))
		((< kind 15.5) ;a ruin: bare concrete, holes where its windows were
			(setq wall (* ruin_wall (+ 0.85 (* 0.25 (lattice2 (* which 1.7))))) window (pane cell (vec2 0.25 0.3) (vec2 0.75 0.8) foot)
				glass (vec3 0.02 0.02 0.02) lit_most 0.0))
		((< kind 16.5) ;a roof
			(setq wall (* roof (+ 0.9 (* 0.2 (lattice2 (floor (* (vec2 u v) 0.25)))))) window 0.0))
		((< kind 17.5) ;trim, stone or concrete
			(setq wall (* trim_stone (+ 0.9 (* 0.15 (lattice2 (floor (* (vec2 u v) 0.7)))))) window 0.0))
		((< kind 18.5) ;metal
			(setq wall (* metal (+ 0.9 (* 0.1 (fract (* id 11.0))))) window 0.0))
		((< kind 19.5) ;a railing, dark glass in a frame
			(setq wall (mix (* glass 0.6) paint_dark (lines v 0.5 0.06 (:y foot))) window 0.0))
		((< kind 20.5) ;a shop's sign, its colour of its hash, lit by night
			;its colour in its kind, buildings.inc
			(defq hue (* (- kind 20.0) 2.5))
			(setq wall (+ (vec3 0.25) (* 0.6 (+ (vec3 0.5) (* 0.5 (cos (* 6.283 (+ (vec3 hue) (vec3 0.0 0.33 0.67))))))))
				window 0.0 lamp wall)
			(setq glow (* (* night lights) 0.5)))
		((< kind 21.5) ;an awning, striped of its colour, in its kind, and white
			(defq hue (* (- kind 21.0) 2.5))
			(setq wall (mix (+ (vec3 0.2) (* 0.5 (+ (vec3 0.5) (* 0.5 (cos (* 6.283 (+ (vec3 hue) (vec3 0.1 0.43 0.77)))))))) paint_light
				(span (fract (/ u 0.6)) 0.5 1.0 (/ (:x foot) 0.17))) window 0.0))
		((< kind 23.5) ;a pane, or a door's
			(defq p (vec2 (fract u) (fract v)) pf (vec2 0.02 0.02) fr (frame-of p pf kind)
				paint paint_light)
			(if (> (fract (* id 3.0)) 0.7) (setq paint paint_dark))
			(setq lit_most 0.45 wall paint window (- 1.0 fr))
			(if (< v 1.0) (setq lit_most 0.85))
			(if (> kind 22.5)
				(setq glass (mix (* wood (+ 0.9 (* 0.2 (lattice2 (vec2 (* (:x p) 3.0) (* (:y p) 30.0)))))) glass
						(* (span (:x p) 0.15 0.85 0.02) (span (:y p) 0.5 0.9 0.02))) wall paint_dark)))
		((< kind 24.5) ;the dark of an opening
			(setq wall (vec3 0.02 0.02 0.02) window 0.0))
		((< kind 29.5) ;a window with its bars
			(defq p (vec2 (fract u) (fract v)) pf (vec2 0.02 0.02) fr (frame-of p pf kind)
				paint paint_light)
			(if (> (fract (* id 3.0)) 0.7) (setq paint paint_dark))
			(setq lit_most 0.45 wall paint window (- 1.0 fr))
			(if (< v 1.0) (setq lit_most 0.85)))
		((< kind 30.5) ;brick, laid in courses, each brick its own shade
			(defq course (floor (/ v 0.075)) shift (* 0.5 (fract (* course 0.5)))
				brick_at (floor (+ (/ u 0.225) shift))
				tone (+ 0.8 (* 0.35 (lattice2 (vec2 brick_at course))))
				mortar_at (max (lines v 0.075 0.012 (:y foot)) (lines (+ u (* shift 0.225)) 0.225 0.012 (:x foot))))
			(setq wall (mix (* (* brick (+ 0.85 (* 0.3 (fract (* id 7.0))))) tone) mortar (* mortar_at 0.8)) window 0.0))
		((< kind 31.5) ;an office's panels and their joints
			(setq wall (* panel (+ 0.92 (* 0.12 (lattice2 (floor (vec2 (/ u 1.5) (/ v 0.95))))))
				(- 1.0 (* 0.5 (max (lines u 1.5 0.02 (:x foot)) (lines v 0.95 0.02 (:y foot)))))) window 0.0))
		((< kind 32.5) ;flats' render, a little weathered
			(setq wall (* flats_wall (+ 0.8 (* 0.3 (fract (* id 13.0)))) (+ 0.93 (* 0.1 (lattice2 (floor (vec2 (/ u 2.0) (/ v 2.0)))))))
				window 0.0))
		((< kind 33.5) ;a shed's cladding in ribs
			(setq wall (* cladding (+ 0.8 (* 0.3 (fract (* id 5.0)))) (- 1.0 (* 0.3 (lines u 0.3 0.06 (:x foot))))) window 0.0))
		((< kind 34.5) ;a ruin's concrete, its shuttering's lines and stains
			(setq wall (* ruin_wall (+ 0.85 (* 0.2 (lattice2 (floor (vec2 (/ u 1.2) (/ v 0.6))))))
				(- 1.0 (* 0.35 (lines v 0.6 0.02 (:y foot))))) window 0.0))
		((< kind 36.5) ;a tree's bark, its furrows up it
			(setq wall (* bark (+ 0.85 (* 0.3 (fract (* id 7.0)))) (- 1.0 (* 0.35 (lines u 0.09 0.03 (:x foot))))) window 0.0))
		((< kind 37.5) ;a tree's leaves, its shade of green in its kind, trees.inc: in
			;clumps, lighter and darker, the light broken through them, its
			;speckle faded as the pixel grows wider than a leaf, each where it
			;was as it stood, so it moves with the clump thrown
			(defq hue (* (- kind 37.0) 2.5) fine (clamp (- 1.5 (* pixel far 8.0)) 0.0 1.0)
				clump (noise3 (* stood 0.9)) speck (noise3 (* stood 7.0)))
			(setq wall (* (mix leaf_dark leaf_light (clamp (+ (* hue 0.7) (* clump 0.5) -0.1) 0.0 1.0))
					(+ 0.75 (* 0.5 (mix 0.5 speck fine))))
				window 0.0
				n (normalize (+ n (* 0.7 (- (vec3 (noise3 (* stood 2.1)) (noise3 (+ (* stood 2.1) 17.0)) (noise3 (+ (* stood 2.1) 31.0))) 0.5))))))
		((< kind 38.5) ;a lamp's post and arm, painted
			(setq wall post_paint window 0.0))
		((< kind 39.5) ;a lamp's head, its glass aglow by night as its light
			(setq wall head_glass window 0.0 lamp lamp_colour glow (* lamps_on 2.5)))
		(:t ;a lamp's head broken, its glass dark
			(setq wall (* head_glass 0.3) window 0.0)))
	;lit by the day: the light from its way, the sky's, and the windows as
	;they are, then the lit ones by night
	(defq lit_by (* (max (dot n sun) 0.0)
			(shade sun_at near_at close_at n sun sun_on sun_texels sun_bias near_texels near_bias close_texels close_bias))
		grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		all (+ (* daylight (* 0.9 lit_by)) (* grey (* 0.7 (+ 0.55 (* 0.45 (:y n))))) (vec3 0.04))
		on (* (* night lights) (* window (clamp (* (- lit_most lit) 8.0) 0.0 1.0))))
	;and the street lamps' by night
	(if (> lamps_on 0.0) (setq all (+ all (* lamps_on (lamps place n waves)))))
	;and of what is fired and goes off
	(if (> lights_on 0.0) (setq all (+ all
		(lights-four light0 light1 light2 light3 hue0 hue1 hue2 hue3 place n)
		(lights-four light4 light5 light6 light7 hue4 hue5 hue6 hue7 place n))))
	(setq colour (+ (* (mix wall glass window) (mix all (vec3 1.0) (* window 0.5)))
		(* lamp (+ (* on (+ 0.6 (* 0.4 (fract (* lit 17.0))))) glow))))
	(vec4 (mix colour haze (ease haze_near haze_far far)) 1.0))
