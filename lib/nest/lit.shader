;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A frame of a world made of leaves, a pixel shader, all of the picture by
; the one square, lib/gpu/shaders/sky_vertex.shader: a ray from the eye
; through a tree of boxes to the leaf it meets, ./nest.shader, one from there
; to the sun and to each lamp by it, and what is about it. Voxel's and Chess's
; frames are of it, given by ./lit.inc.
;
; Drawn again it smooths its edges: the frame it drew is read, and where a
; pixel is not like those by it more rays go through that one, and it is
; the mean of them all. It is the light that is looked at, so the edges of
; a shade, of what is in a mirror and of a pattern are edges too. What is
; thinner than a pixel, and was met by none there, is not found.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/nest.shader")
(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/paint.shader")
(import "lib/gpu/shaders/material.shader")
(import "./lit_names.inc")
(import "./given.shader")
(import "./space.shader")

;the frame as it was drawn, whose edges are smoothed
(deftexture frame)
;what each thing is of, ./stuff.inc
(deftexture colours)
;the panels of a hull, their slopes, sixteen of them, four by four
(deftexture panels_bump :mip)
;the veins of polished stone, ./marble_bake.shader
(deftexture marble_veins :mip)
;bricks, and slabs of concrete, ./walls_bake.shader
(deftexture wall_sheet :mip)
;the stones of a road, ./road_bake.shader
(deftexture road_grain :mip)

;the grain of wood, ./wood_bake.shader
(deftexture wood_grain :mip)

;how far off what it is on a ray starts, and that much more for each it has come, as it is
;met a hair off
(defconst clear_of 0.02 clear_more 0.0004
	;the least of what a mirror shows that is worth a ray of its own
	faint 0.08
	;and of one that is a material of the palette, as a polished stone has only such
	faint_own 0.03
	;below how much of it what is in a mirror is seen by a glimpse alone, as
	;what is in the last of them always is
	dim 0.25
	;and so is what is in one that is further off than this
	mirror_far 500.0
	;how far off a thing can be and still shade a place, voxels, less and
	;less of it from a bit over half of that on
	shade_far 512.0)

;the eye, its ways, the way to the sun and its light,
;the air far off, level and overhead
(definput :vec3 eye forward right up sun light haze above)
;how wide and high the frame is at a distance of 1, or as it is, if its rays are all side by side
(definput :vec2 spread)
;how wide the sun is, for each so far off what is in its way is, wider than it is so that it shows
(definput :float sun_wide)
(definput :int parallel)
;the craft's own lamp: where it hangs, the way it shines, and its light, none
;if it is off
(definput :vec3 beam_at beam_way beam)
;how far that reaches, and how big round it is, for how soft its shadows are, none of it for an edge that is
;sharp; and how much of the way it shines a place has to be to be in it at all, and in the full of it
(definput :float beam_far beam_big)
(definput :vec2 beam_cone)
;how far is seen, all of it air by then, and what is drawn, a +vox_look
(definput :float far)
;what the eye itself sees where there is nothing, over how much of it there is, 0 to 1, of what
;is there: so a room may be dark to look at, and still be in all that shines
(definput :vec4 backdrop)
(definput :int look)
;how many mirrors are seen each in the one before it, the last of them by a glimpse alone
(definput :int mirrors_deep)
;how many things a ray meets, of +lit_meets_most, what is after them by a glimpse; the same of a ray more of an
;edge; and how many times a ray in solid glass is turned back in by its sides, of +lit_turns_most
(definput :int meets_deep meets_edge turns_deep)
;how dark it is, 0 by day to 1 by night
(definput :float night)
;how far the ripples of water are through their turn, 0 to 1, that begins again as it was
(definput :float water_clock)
;what is about the world, a +vox_sky; and of space, the planet and its look,
;./space.shader
(definput :int about)
(definput :vec3 planet pole meridian air_blue air_red)
(definput :vec2 sky_pixels planet_pixels)
(definput :float cloud_clock)
(definput :vec4 storm0 storm1 storm2)

;how many rays more an edge has, none for the frame itself; how far round the pixel the first of those rays is, of the way
;from one to the next; and how big a pixel is of the frame, 0 to 1 across it
(definput :int edge_rays)
;and how unlike two pixels are that have an edge between them
(definput :float edge_from edge_least)
(definput :vec2 pixel)
;what this pass draws, a +vox_drawn, and of one held still how many rays a pixel has had
(definput :int drawing still_had)

;of how many rays at the most a picture held still is the mean, each more then in place of some of what it has
;had, so a light that moves slowly is followed as long as more are drawn
(defconst still_most (- (float +lit_still_most) 1.0))

(defvarying :vec2 screen)

;how far each ray of a pixel but the first is from the middle of it, of the half of
;one, and a whole turn
(defconst edge_reach 0.7 edge_turn "6.283185307179586")

;what is seen a way that nothing is in: the air, and the sun in it, or space
(defun beyond :vec3 (:vec3 way)
	(if (= about +vox_sky_space)
		(return (space-at way sun planet pole meridian sky_pixels planet_pixels cloud_clock storm0 storm1 storm2 air_blue air_red)))
	(+ (mix haze above (pow (clamp (+ 0.5 (* 0.5 (:y way))) 0.0 1.0) 1.5))
		(* light 0.35 (pow (max (dot way sun) 0.0) 24.0))))

;how open a place is, by how far off all there is two places over it are: as far as
;they are over it, if nothing else is near. All that is so near the first is as near the
;second, so where nothing is by that the first is not asked
(defconst hollow_near 6.0 hollow_far 15.0)

(defun open-over :float (:vec3 p s)
	(defq shut 0.0)
	(for (r 0 2)
		(defq reach (if (= r 0) hollow_far hollow_near) off (nest-off (+ p (* s reach)) reach))
		(if (and (= r 0) (>= off reach)) (return 1.0))
		(setq shut (+ shut (* (if (= r 0) 0.4 0.45) (clamp (- 1.0 (/ off reach)) 0.0 1.0)))))
	(- 1.0 shut))

;one channel of a pixel, 0 to 1, as the byte it is
(defun as-byte :int (:float c)
	(int (+ (* c (float +vox_byte)) 0.5)))

;a row of what a stuff is
(defun stuff-of :vec4 (:int of row)
	(texture colours (/ (+ (vec2 (float of) (float row)) 0.5) (vec2 (float +vox_mats) (float +vox_row_size)))))

;how bright a material that gives light is, more than what merely glows, by how much light goes on in it
(defconst lit_bright 5.0)
(defun bright-of :float (:int of)
	(if (< of +vox_mat_own_first) 1.0 (if (= (as-byte (:w (stuff-of of +vox_row_two))) +material_lit) (+ 1.0 (* lit_bright (:x (stuff-of of +vox_row_worked)))) 1.0)))

(defun finish-of :int (:int of)
	(as-byte (:x (stuff-of of +vox_row_light))))

;how much of its light a thing has, by its own number and the second row of what it is of:
;all of it, or, of what is on only by night, as much as has come on
(defun wake-of :float (:float own :vec4 more)
	(if (= (logand (as-byte (:x more)) +vox_finish_nightly) 0) (return 1.0))
	(woken night (lattice3 (vec3 own 7.0 3.0))))

;how much of a light comes through a pane of glass, and how far past one a ray goes on from
(defconst pane_clear 0.92 pane_past 0.02)

;glass that is solid: how thick a thing as big as its shape is to have all of its colour, one made
;smaller being as deep a colour, and what of the sun comes through it where it is met
;at a slant, and straight on
(defconst solid_deep 40.0 solid_dim 0.12 solid_bright 1.7
	;and in one that is met by steps, whose every side is felt for, no more than this many
	solid_turns_felt 2)

;how much slower light is in what is clear than in the air, 0 for a pane, that bends nothing
(defun slow-of :float (:int of)
	(/ (float (as-byte (:y (stuff-of of +vox_row_light)))) (float +vox_slow_1)))

;the colour of what is seen by so much of a stuff
(defun deep-tint :vec3 (:vec3 tone :float thick)
	(exp (* (log (max tone (vec3 0.01))) (/ thick solid_deep))))

;what of the sun a thing of solid glass lets by to a place, by how straight on it is met: it is
;brought together behind the middle of it, and away from its edge. As it looks, and not as it goes
(defun solid-lets :vec3 (:vec3 p way tone :int at)
	(* tone (mix solid_dim solid_bright (pow (abs (dot way (nest-out p at))) 3.0))))

;what of a light comes through one run to a place from so far off: its colour by any
;glass in the way, and how far off the nearest that is no glass is, light_free if none.
;In any order, and done once one is as near as enough, as none of it comes then
(defconst light_free 1000000.0)

(defun light-by :vec4 (:int run :vec3 from way over :float most enough :vec3 tint)
	(defq head (nest-four (* run +nest_run_size)) rows (int (:x head)) count (int (:y head)) things (int (:w head)) row 0 best most out tint hit :nil)
	(for (n 0 nest_looks)
		(if (or (>= row count) (and hit (<= best enough))) (break))
		(defq at (+ rows (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x)) span (nest-span from over (:xyz lo) (:xyz hi))
			in (max (:x span) 0.0) end (min (:y span) best))
		(cond
			((or (> (:x lo) (:x hi)) (> in end)) (setq row (int (:w lo))))
			(:t (setq row (+ row 1))
				(when (> (:w hi) 0.5)
					(defq thing (+ things (* (- (int (:w hi)) 1) +nest_thing_size)) along (thing-met from way thing in end))
					(when (>= along 0.0)
						(defq of (nest-stuff (+ from (* way along)) thing))
						(if (= (logand (finish-of of) +vox_finish_clear) 0)
							(setq best along hit :t)
							(setq out (* out pane_clear (:xyz (stuff-of of +vox_row_shade))))))))))
	(vec4 out (if hit best light_free)))

;how much of a light so far off comes to a place, by way of any glass, its
;colour that of the glass. Round after round of what is still, if the world goes round
(defun light-to :vec3 (:vec3 from way :float most)
	(defq over (nest-over way) round (nest-around) at (nest-home from round) enough (- most 0.001) gone 0.0 near most tint (vec3 1.0) moves :nil)
	(for (r 0 nest_rounds_all)
		(if (= r nest_rounds) (setq moves :t))
		(defq leave (nest-leave at over round) left (- most gone) got (light-by (if moves +nest_in_moves +nest_in_still) (if moves from at) way over
			(if moves near (min leave left)) (if moves enough (- enough gone)) tint))
		(setq tint (:xyz got) near (if moves (min near (:w got)) (min most (+ gone (:w got)))))
		(if (<= near enough) (return (vec3 0.0)))
		(if moves (return tint))
		(if (or (< near most) (>= leave left)) (setq moves :t) (setq gone (+ gone leave) at (nest-next at way over round leave))))
	tint)

;how little of the sun is none of it; how soft the edge of a loose box is at most, by how
;thick it is, as walls are built of them, and that of what stands still, as good as any
(defconst sun_least 0.02 loose_soft 0.2 still_soft 1000.0)

;what of the sun comes through one run to a place, gone so far from it before: its colour by any
;glass in the way, and how much of it nothing covers. A thing covers more the further in from its
;edge the ray goes, over how wide the sun is from there, and what they all cover is added, as two
;that are against each other cover all of it where they meet; but of what only casts a shade, and is put over
;what it is the shade of in any way, the most that any covers is. What is in the way is less and
;less so from a bit over half of most on
(defun sun-by :vec4 (:int run :vec3 from way over :float gone out most wide :vec4 had)
	(defq head (nest-four (* run +nest_run_size)) rows (int (:x head)) count (int (:y head)) things (int (:w head)) row 0 tint (:xyz had) bare (:w had))
	(for (n 0 nest_looks)
		(if (or (>= row count) (< bare sun_least)) (break))
		(defq at (+ rows (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x)) span (nest-span from over (:xyz lo) (:xyz hi))
			in (max (:x span) 0.0) end (min (:y span) out))
		(cond
			((or (> (:x lo) (:x hi)) (> in end)) (setq row (int (:w lo))))
			(:t (setq row (+ row 1))
				(when (> (:w hi) 0.5)
					(defq thing (+ things (* (- (int (:w hi)) 1) +nest_thing_size)) got (thing-lets from way thing in end wide gone (if (= run +nest_in_moves) loose_soft still_soft)))
					(when (< (:x got) 1.0)
						(defq of (nest-stuff (+ from (* way (:y got))) thing))
						(if (= (logand (finish-of of) +vox_finish_clear) 0)
							(progn
								(defq covers (* (- 1.0 (:x got)) (- 1.0 (ease (* 0.6 most) most (+ gone (:y got))))))
								(setq bare (if (= run +nest_in_shades) (min bare (- 1.0 covers)) (- bare covers))))
							(progn
								(defq through (:xyz (stuff-of of +vox_row_shade)))
								(if (> (slow-of of) 0.0) (setq through (mix (vec3 1.0) (solid-lets (+ from (* way (:y got))) way through thing) (- 1.0 (:x got)))))
								(setq tint (* tint pane_clear through)))))))))
	(vec4 tint bare))

;what of the sun, or of a light so wide for each so far off, comes to a place, 0 to 1 of each colour, round after round
(defun sun-to :vec3 (:vec3 from way :float most wide)
	(defq over (nest-over way) round (nest-around) at (nest-home from round) gone 0.0 got (vec4 1.0))
	(for (r 0 nest_rounds_all)
		;the first is of what moves, or of what casts its shade for it
		(defq still (> r 0) leave (nest-leave at over round) left (- most gone))
		(if (and still (< (:w got) sun_least)) (return (vec3 0.0)))
		(setq got (sun-by (if still +nest_in_still (if (> (:y (nest-four (* +nest_in_shades +nest_run_size))) 0.5) +nest_in_shades +nest_in_moves))
			(if still at from) way over gone (if still (min leave left) most) most wide got))
		(when still
			(if (>= leave left) (break))
			(setq gone (+ gone leave) at (nest-next at way over round leave))))
	(* (:xyz got) (max (:w got) 0.0)))

;how a place is lit: p the place, a hair out of what it is on, s its way out, and face the way out of
;what it is on, or in; how open it is as it is in that, how much it faces the sun, and what of the sun
;comes to it. And how much of the sun that is, 0 to 1
(defun lit-at :vec4 (:vec3 p s face :float opened facing :vec3 bare)
	(defq open opened)
	(when (and (/= look +vox_look_unoccluded) (/= look +vox_look_plain))
		(setq open (* opened (open-over p face))))
	(vec4 (+ (* light facing bare) (* (mix (* haze 0.55) (mix above haze 0.5) (+ 0.5 (* 0.5 (:y s)))) 0.7 open)) (max (:x bare) (max (:y bare) (:z bare)))))

;the least of a lamp's light that is worth a ray
(defconst lamp_least 0.04)

;how strong the eye's own lamp is at a place so far from it, a way to it
(defun beam-strong :float (:vec3 dir :float d)
	(* (max 0.0 (- 1.0 (/ (* d d) (* beam_far beam_far)))) (ease (:x beam_cone) (:y beam_cone) (- (dot dir beam_way))) (if (> (:x beam) 0.0) 1.0 0.0)))

;how bright the air glows round a lamp, a small one less, and how near it is all of that;
;how near a lamp nothing is asked to be in its light, as what holds it is there; and the
;most lamps looked at for a ray, and for a place, the eye's own among those
(defconst halo_bright 4.0 halo_near 16.0 lamp_clear 1.0 halos_most 64 lamps_most 25)

;the first row of the lamps from one on that is a lamp's and met by a ray that goes so far
;where that glows, below 0 if there is none. A lamp's box is as big as it lights, so each
;side of any is as much further in as that is more than it glows
(defun lamp-met :int (:int from :vec3 at over :float most)
	(defq less (vec3 (- (float +vox_lamp_reach) (float +vox_lamp_halo))) head (nest-four (* +nest_in_lamps +nest_run_size)) rows (int (:x head)) count (int (:y head)) row from)
	(for (n 0 nest_looks)
		(if (>= row count) (return -1))
		(defq to (+ rows (* row +nest_size)) lo (nest-four to) hi (nest-four (+ to +nest_hi_x)) span (nest-span at over (+ (:xyz lo) less) (- (:xyz hi) less)))
		(cond
			((or (> (:x lo) (:x hi)) (> (max (:x span) 0.0) (min (:y span) most))) (setq row (int (:w lo))))
			((> (:w hi) 0.5) (return row))
			(:t (setq row (+ row 1)))))
	-1)

;the air that glows round the lamps a ray goes by, so far along it: the light
;falls off by the square of how far from the lamp it is, to none at
;+vox_lamp_halo, and all of that along the ray has a sum that is known. gone is how
;far the eye's ray had come before this, by mirrors: it is lost in the air as all
;else is
(defun halos :vec3 (:vec3 from way :float along gone)
	(defq over (nest-over way) round (nest-around) place (nest-home from round) been 0.0 out (vec3 0.0) big (* (float +vox_lamp_halo) (float +vox_lamp_halo)))
	(for (r 0 nest_rounds)
		(defq leave (nest-leave place over round) left (- along been) here (min leave left) row 0)
		(for (n 0 halos_most)
			(setq row (lamp-met row place over here))
			(if (< row 0) (break))
			(defq at (nest-thing-of +nest_in_lamps row) lamp (nest-four at) of (int (:w lamp)) to (- (:xyz lamp) place) mid (dot to way) off (- (dot to to) (* mid mid)))
			(setq row (+ row 1))
			(when (< off big)
				;in and out of it, from its middle
				(defq half (sqrt (- big off)) in (- (max 0.0 (- mid half)) mid) end (- (min here (+ mid half)) mid) near (sqrt (+ off halo_near)))
				(if (> end in)
					(setq out (+ out (* (:xyz (stuff-of of +vox_row_shade)) (wake-of (elem-get nest_rows (+ at +nest_thing_own)) (stuff-of of +vox_row_light))
						(min 1.0 (/ (elem-get nest_rows (+ at +nest_thing_big)) (float +vox_lamp_big))) (- 1.0 (pow (clamp (/ (+ gone been mid) far) 0.0 1.0) 8.0))
						(max 0.0 (- (/ (- (atan2 end near) (atan2 in near)) near) (/ (- end in) (+ big halo_near))))))))))
		(if (>= leave left) (break))
		(setq been (+ been leave) place (nest-next place way over round leave)))
	(* out halo_bright))

;what the lamps by a place light it by: its way out, the way it mirrors the eye, its own
;colour, that of a glint in it, and how glossy it is. Each that reaches it has a ray of
;its own. The first is the eye's own lamp: the way to it, how far, how strong it is, and if it is wide
;what of it comes to the place, as the sun's does
(defun lamps-at :vec3 (:vec3 at s glance tone tint :float gloss :vec3 own_dir :float own_d own :vec3 own_through)
	(defq out (vec3 0.0) reach (float +vox_lamp_reach) row 0 home (nest-home at (nest-around)))
	(for (n 0 lamps_most)
		(defq dir own_dir near (- own_d lamp_clear) strong own colour beam lets own_through asks (<= beam_big 0.0))
		(when (> n 0)
			(setq row (nest-touch +nest_in_lamps row home 0.0))
			(if (< row 0) (break))
			(defq from (nest-thing-of +nest_in_lamps row) lamp (nest-four from) of (int (:w lamp)) size (elem-get nest_rows (+ from +nest_thing_big))
				to (- (:xyz lamp) home) d (length to) more (stuff-of of +vox_row_light)
				;less the further, none at its reach, and what is next to none is none
				fade (max 0.0 (- 1.0 (/ (* d d) (* reach reach)))))
			(setq row (+ row 1) dir (/ to (max d 0.001)) near (- d size lamp_clear) colour (:xyz (stuff-of of +vox_row_shade)) lets (vec3 1.0) asks :t
				strong (if (> d size) (- (/ (* 1.4 fade fade (wake-of (elem-get nest_rows (+ from +nest_thing_own)) more) (/ (float (as-byte (:y more))) (float +vox_strong_1))) (+ 0.2 (/ (* d d) 1600.0))) lamp_least) 0.0)))
		(when (and (> strong 0.0) (> (dot s dir) 0.0))
			(if (and asks (/= look +vox_look_unshaded)) (setq lets (light-to at dir near)))
			(if (> (max (:x lets) (max (:y lets) (:z lets))) 0.0)
				(setq out (+ out (* strong lets colour (given-back dir s glance tone tint gloss)))))))
	out)

;what the air has of what is that far off: next to none for most of the way,
;then all of it at far. In space, none
(defun mist-at :float (:float gone)
	(if (= about +vox_sky_space) 0.0 (pow (min 1.0 (/ gone far)) 8.0)))

;how wide the line round a bay is, and a rib where its two barrels meet
(defconst bay_big (float +vox_bay_big) tile_big (float +vox_tile_big) bay_line 1.5 bay_rib 1.6)

;a city: half how wide a road is, half how wide the line down it, how long a dash of that and
;the gap after it are, how far from a crossing's middle its stripes are, from and to, and
;how far apart those
(defconst plot_big (float +vox_plot_big) plots (float +vox_plots) floor_high (float +vox_floor_high) floor_first (float +vox_floor_first)
	road_half (* 0.5 (float +vox_road_wide)) road_line 0.7 road_dash 16.0 cross_from 28.0 cross_to 38.0 cross_stripe 6.0
	;how wide a shop's window is and from where to where up it is, and how many of a tower's are lit by night
	shop_bay 16.0 shop_low 3.5 shop_high 13.5 windows_lit 0.4
	;how far back the windows of brick and of concrete are, and how far off that is no more to be seen
	window_deep 1.5 window_far 900.0)

;how wide a bay of a tower's front that is not round is, by if it is the shops
(defun front-wide :float (:int of :bool low)
	(cond (low shop_bay) ((<= of +vox_mat_front_brown) (float +vox_bay_brick)) ((<= of +vox_mat_front_pale) (float +vox_bay_concrete)) (:t (float +vox_bay_clad))))

;what a place of the streets is of: the road, with a line down the middle of it in dashes, and
;stripes to go over it by at each side of each crossing
(defun street-at :int (:vec3 p)
	(defq q (abs (- (:xz p) (* plot_big (floor (+ 0.5 (/ (:xz p) plot_big)))))) across (min (:x q) (:y q)) along (max (:x q) (:y q))
		run (if (< (:x q) (:y q)) (:z p) (:x p)))
	(cond
		((> across road_half) +vox_mat_tarmac)
		((and (> along cross_from) (< along cross_to)) (if (< (mod across cross_stripe) (* 0.5 cross_stripe)) +vox_mat_road_paint +vox_mat_tarmac))
		((and (> along cross_to) (and (< across road_line) (< (mod run road_dash) (* 0.5 road_dash)))) +vox_mat_road_paint)
		(:t +vox_mat_tarmac)))

;where on the front of a tower a place is, in the middle of its plot: which bay it is in, on from
;0 for each side of it, which floor, below 0 the shops, and how far along the bay and up the floor, 0 to 1
(defun front-at :vec4 (:int of :vec3 p)
	(defq q (- (mod (:xz p) plot_big) (* 0.5 plot_big)) side_x (> (abs (:x q)) (abs (:y q))) low (< (:y p) floor_first)
		rise (if low (- (/ (:y p) floor_first) 1.0) (/ (- (:y p) floor_first) floor_high)) along 0.0)
	(if (>= of +vox_mat_front_round)
		(setq along (* (+ 0.5 (/ (atan2 (:y q) (:x q)) edge_turn)) (float +vox_bays_round)))
		;the sides one after another, 32 bays to each
		(setq along (+ (/ (if side_x (:y q) (:x q)) (front-wide of low)) 16.0 (if side_x 32.0 0.0) (if (> (if side_x (:x q) (:y q)) 0.0) 64.0 0.0))))
	(vec4 (floor along) (floor rise) (fract along) (fract rise)))

;a chance of its own that each window has
(defun front-chance :float (:vec4 at :vec3 p :float more)
	(defq plot (mod (floor (/ (:xz p) plot_big)) plots))
	(lattice3 (vec3 (:x at) (+ (:y at) 8.0 more) (+ (:x plot) (* plots (:y plot))))))

;how far out from the middle of its bay a window is, and from where to where up its floor, all of 1
(defun front-window :vec3 (:int of :bool low)
	(cond
		(low (vec3 0.44 (/ shop_low floor_first) (/ shop_high floor_first)))
		((<= of +vox_mat_front_brown) (vec3 0.27 0.27 0.8))
		((<= of +vox_mat_front_pale) (vec3 0.42 0.35 0.85))
		(:t (vec3 0.45 0.12 0.93))))

;what a tower is built of
(defun front-wall :int (:int of)
	(cond
		((= of +vox_mat_front_red) +vox_mat_brick_red)
		((= of +vox_mat_front_buff) +vox_mat_brick_buff)
		((= of +vox_mat_front_brown) +vox_mat_brick_brown)
		((= of +vox_mat_front_concrete) +vox_mat_concrete)
		((= of +vox_mat_front_pale) +vox_mat_concrete_pale)
		((or (= of +vox_mat_front_dark) (= of +vox_mat_front_round)) +vox_mat_clad_dark)
		(:t +vox_mat_clad_pale)))

;what a place of a tower's front is of: a window, lit by night or not, or what it is built of
(defun front-of :int (:int of :vec3 p)
	(defq at (front-at of p) low (< (:y at) 0.0) open (front-window of low))
	(if (and (< (abs (- (:z at) 0.5)) (:x open)) (and (> (:w at) (:y open)) (< (:w at) (:z open))))
		(return (if (or low (< (front-chance at p 0.0) windows_lit)) +vox_mat_window_lit +vox_mat_window)))
	(front-wall of))

;a window of brick or of concrete is back from its front, though what is met is flat: from where on
;the front it is seen, s out of that, how far on along way it is to the window, or to a side of the
;opening, and which: 0 it is not back, 1 the window, 2 a side across, 3 one up or down. And
;how open that is to what is about, less by the sides and further in, and does the sun come to it, 1 or 0
(defun set-back :vec4 (:int of :vec3 p s way :float gone)
	(defq none (vec4 0.0 0.0 1.0 1.0) in (- (dot way s)))
	(if (or (< of +vox_mat_front_first) (or (> of +vox_mat_front_pale) (or (> gone window_far) (or (> (abs (:y s)) 0.5) (< in 0.02))))) (return none))
	(defq q (- (mod (:xz p) plot_big) (* 0.5 plot_big)) side_x (> (abs (:x s)) (abs (:z s))))
	;by a corner where the two do not agree which side it is of, none
	(if (/= side_x (> (abs (:x q)) (abs (:y q)))) (return none))
	(defq at (front-at of p) low (< (:y at) 0.0) open (front-window of low) high (if low floor_first floor_high) wide (front-wide of low)
		half (* 0.5 (vec2 (* 2.0 (:x open) wide) (* (- (:z open) (:y open)) high)))
		;where in the opening, from the middle of it, and the ways the eye and the sun go across and up it
		on (vec2 (* (- (:z at) 0.5) wide) (* (- (:w at) (* 0.5 (+ (:y open) (:z open)))) high))
		go (vec2 (if side_x (:z way) (:x way)) (:y way)) to_sun (vec2 (if side_x (:z sun) (:x sun)) (:y sun)))
	(if (or (>= (abs (:x on)) (:x half)) (>= (abs (:y on)) (:y half))) (return none))
	;the further off the less it is back, so that it is not gone at once
	(defq sunk (* window_deep (- 1.0 (ease (* 0.5 window_far) window_far gone))) to_side (/ (- (* half (vec2 (if (> (:x go) 0.0) 1.0 -1.0) (if (> (:y go) 0.0) 1.0 -1.0))) on) go)
		x_to (if (= (:x go) 0.0) far (:x to_side)) y_to (if (= (:y go) 0.0) far (:y to_side)) back (/ sunk in) along (min back (min x_to y_to))
		what (cond ((= along back) 1.0) ((= along x_to) 2.0) (:t 3.0)) there (+ on (* go along)) down (* along in)
		;a side so near shuts out this much of what is about
		gap (- half (abs there)) shut (* 0.5 (- 1.0 (/ gap (sqrt (+ (* gap gap) (* down down) 0.0001)))))
		openness (if (= what 1.0) (* (- 1.0 (:x shut)) (- 1.0 (:y shut))) (- 1.0 (* 0.55 (/ down (max sunk 0.001)))))
		out (dot sun s) sunny 0.0)
	(when (> out 0.0)
		(defq leaves (abs (+ there (* to_sun (/ down out)))))
		(if (and (<= (:x leaves) (+ (:x half) 0.001)) (<= (:y leaves) (+ (:y half) 0.001))) (setq sunny 1.0)))
	(vec4 along what openness sunny))

;the number of its own a place has, by which it comes on as it gets dark: its thing's, or its
;window's on the front of a tower
(defun own-of :float (:int of :vec3 p :float own)
	(if (or (< of +vox_mat_front_first) (> of +vox_mat_front_last)) (return own))
	(floor (* 289.0 (front-chance (front-at of p) p 97.0))))

;what a place is of that is of others by where it is: a floor of dark tiles and light by turns,
;a line of gold round each bay of it, a vault with a rib of gold up from each pillar, and a
;city's streets and fronts
(defun worked :int (:int of :vec3 p)
	(if (or (< of +vox_mat_worked_first) (> of +vox_mat_front_last)) (return of))
	(if (>= of +vox_mat_front_first) (return (front-of of p)))
	(if (= of +vox_mat_street) (return (street-at p)))
	(defq q (abs (- (mod (:xz p) bay_big) (* 0.5 bay_big))) tile (floor (/ (:xz p) tile_big)))
	(cond
		((= of +vox_mat_vaulted) (if (< (abs (- (:x q) (:y q))) bay_rib) +vox_mat_gold +vox_mat_plaster))
		((> (max (:x q) (:y q)) (- (* 0.5 bay_big) bay_line)) +vox_mat_gold)
		((< (mod (+ (:x tile) (:y tile)) 2.0) 0.5) +vox_mat_marble)
		(:t +vox_mat_stone_white)))

;what is seen by the way in what mirrors only a little: what is there, by its
;own colour and what light is all about, with no shadows and no lamps looked for
(defun glimpse :vec3 (:vec3 from way :float most gone)
	(defq met (nest-met from way most :nil) none (< (:y met) 0.0) air (beyond way) glows (halos from way (if none most (:x met)) gone))
	(if none (return (+ air glows)))
	(defq at (int (:y met)) place (+ from (* way (:x met))) is (nest-stuff place at) of (worked is place) more (stuff-of of +vox_row_light) glow (* (wake-of (own-of is place (elem-get nest_rows (+ at +nest_thing_own))) more) (:z more)))
	(+ (mix (* (:xyz (stuff-of of +vox_row_shade)) (+ (* 0.6 (mix above haze 0.5)) (* 0.2 light) (* (if (> beam_big 0.0) 0.2 0.0) beam) (* glow 1.3 (bright-of of)))) air (mist-at (+ gone (:x met)))) glows))

;how big a block of a chequer is, and how far apart the lines of what is lined are, and how wide
(defconst chequer_big 16.0 lined_apart 28.0 lined_wide 2.0)

;how big a panel is, one of a hull and one of a tower's cladding, how much its slopes bend the way out of it, how
;far off it is too small to be seen, and how dark its grooves are
(defconst panel_big 32.0 clad_big 8.0 panel_bend 1.3 panel_far 700.0 panel_dark 0.45)

;the way a place faces most, a +vox_face, where it is on a sheet laid flat on
;that, and the way out of it bent by a slope of such a sheet
(defun most-face :int (:vec3 s)
	(defq a (abs s))
	(cond ((and (>= (:x a) (:y a)) (>= (:x a) (:z a))) +vox_face_x) ((>= (:y a) (:z a)) +vox_face_y) (:t +vox_face_z)))

(defun laid :vec2 (:vec3 p :int face)
	(cond ((= face +vox_face_x) (:zy p)) ((= face +vox_face_y) (:xz p)) (:t (:xy p))))

(defun bent-by :vec3 (:vec3 s :vec2 slope :int face)
	(normalize (- s (cond
		((= face +vox_face_x) (vec3 0.0 (:y slope) (:x slope)))
		((= face +vox_face_y) (vec3 (:x slope) 0.0 (:y slope)))
		(:t (vec3 (:x slope) (:y slope) 0.0))))))

;the way out of a place that is in panels, and how open it is, 1 but in a
;groove: laid on it flat along the two ways it faces least
(defun panelled :vec4 (:vec3 p s :float gone big)
	;sixteen designs, four by four, one sheet on after another with no jump in
	;it, as where a sheet jumps it is read as if from far off
	(defq face (most-face s) bump (texture panels_bump (/ (laid p face) (* 4.0 big)))
		slope (* (- (:xy bump) 0.5) panel_bend (max 0.0 (- 1.0 (/ gone panel_far)))))
	(vec4 (bent-by s slope face) (mix 1.0 (:z bump) panel_dark)))

;how far the sheet of a road's grain is across, and how much its
;slopes bend the way out of it
(defconst road_big (float +vox_road_big) road_bend 1.1)

;the same of a road, its stones: how light each is, and flat again far off,
;as the sheet read there is its mean
(defun grained :vec4 (:vec3 p s)
	(defq face (most-face s) bump (texture road_grain (/ (laid p face) road_big)))
	(vec4 (bent-by s (* (- (:xy bump) 0.5) road_bend) face) (+ 0.55 (* 0.9 (:z bump)))))

;what is read of a sheet laid on a place each of the three ways, across x, y
;and z, as one, the more of each the more it faces that way
(defun by-ways :vec4 (:vec3 s :vec4 across_x across_y across_z)
	(defq w (* s s s s))
	(/ (+ (* (:x w) across_x) (* (:y w) across_y) (* (:z w) across_z)) (+ (:x w) (:y w) (:z w))))

;how far that sheet is across laid on the leaves of a tree, how much its slopes bend the way
;out of them, how far on over it each tree's patch is, and the colour a hollow is of theirs, and what stands out
(defconst leafy_big 56.0 leafy_bend 1.6 leafy_on 7.3 leafy_deep (vec3 0.62 0.74 0.66) leafy_high (vec3 1.32 1.2 0.92))

;and on the rubber of a tyre, much finer, how much that bends the way out of it, and how light its hollows are, and what stands out
(defconst tyre_big 6.0 tyre_bend 0.9 tyre_deep 0.6 tyre_high 1.3)

;and of velvet, whose pile is dark looked down into, and bright from the side
(defconst velvet_big 24.0 velvet_bend 0.35 velvet_into 0.55 velvet_along 2.4)

;and of a pearl: what of its colour there is toward its edge, and past that at it
(defconst pearl_rose (vec3 1.1 0.72 0.82) pearl_green (vec3 0.6 0.9 0.86))

;what is read of that sheet laid on leaves each of the three ways, as a tree is round and has
;no face to lay it on: the slope of it along x, y and z, and how high it is, 0 to 1
(defun leafed :vec4 (:vec3 p s)
	(defq at (/ p leafy_big) across_x (texture road_grain (:zy at)) across_y (texture road_grain (:xz at)) across_z (texture road_grain (:xy at)))
	(by-ways s (vec4 0.0 (- (:y across_x) 0.5) (- (:x across_x) 0.5) (:z across_x))
		(vec4 (- (:x across_y) 0.5) 0.0 (- (:y across_y) 0.5) (:z across_y))
		(vec4 (- (:x across_z) 0.5) (- (:y across_z) 0.5) 0.0 (:z across_z))))

;how far the sheet of veins is across
(defconst veins_big (float +vox_veins_big))

;the colour of a place of polished stone: the sheet laid on it each of the
;three ways, the more the way it faces, clouded, and its veins, dark in what
;is light and light in what is dark
(defun veined :vec3 (:vec3 p s tone)
	(defq round (nest-around) at (/ p (vec3 (sheet-by veins_big (:x round)) (sheet-by veins_big (:y round)) (sheet-by veins_big (:z round)))) seen_veins (by-ways s (texture marble_veins (:zy at)) (texture marble_veins (:xz at)) (texture marble_veins (:xy at)))
		vein (if (> (dot tone (vec3 0.3 0.6 0.1)) 0.3) (* tone 0.4) (mix tone (vec3 0.8 0.78 0.7) 0.6)))
	(mix (* tone (+ 0.72 (* 0.5 (:z seen_veins)))) vein (clamp (+ (* 0.85 (:x seen_veins)) (* 0.5 (:y seen_veins))) 0.0 1.0)))

;how far the sheet of walls is across
(defconst walls_big (float +vox_walls_big))

;the colour of a place of a wall, that sheet laid on it as the veins are: each
;brick a little of its own and the mortar between them, or slabs of concrete,
;stained, and the joints of those
(defun walled :vec3 (:vec3 p s tone :int finish)
	(defq at (/ p walls_big) seen_wall (by-ways s (texture wall_sheet (:zy at)) (texture wall_sheet (:xz at)) (texture wall_sheet (:xy at))))
	(if (/= (logand finish +vox_finish_bricks) 0)
		(mix (* tone (+ 0.6 (* 0.8 (:y seen_wall)))) (vec3 0.62 0.59 0.54) (:x seen_wall))
		(* tone (+ 0.3 (* 0.9 (:z seen_wall))))))

;how far the sheet of wood is across
(defconst wood_big (float +vox_wood_big))

;the colour of a place of wood, that sheet laid on it as the veins are, its
;grain level, or up what stands
(defun wooded :vec3 (:vec3 p s tone :int finish)
	(defq at (/ p wood_big) level (/= (logand finish +vox_finish_bricks) 0)
		seen_wood (by-ways s (texture wood_grain (if level (:yz at) (:zy at))) (texture wood_grain (if level (:zx at) (:xz at))) (texture wood_grain (if level (:yx at) (:xy at)))))
	(* tone (+ 0.7 (* 0.75 (:z seen_wood))) (- 1.0 (min 0.7 (+ (* 0.42 (:x seen_wood)) (* 0.25 (:y seen_wood)))))))

;a domino's dots: how big round one is and how far apart they are, how far
;from the middle of a tile that of its half is, half how wide its line is and
;half how long, and how steep the hollow of each is at its edge
(defconst pip_big 0.95 pip_apart 2.4 pip_half 4.0 pip_line 0.35 pip_line_long 3.6 pip_steep 0.9 pip_soft 0.08
	pip_tone (vec3 0.94 0.92 0.86))

;is a dot of so many there, by which of the nine places along and across it is
(defun pip-there :bool (:vec2 which :int many)
	(defq both (* (:x which) (:y which)))
	(cond
		((> both 0.5) (>= many 2))
		((< both -0.5) (>= many 4))
		((> (abs (:y which)) 0.5) (>= many 6))
		((> (abs (:x which)) 0.5) :nil)
		(:t (= (logand many 1) 1))))

;the dots and the line of a domino, by where on it a place is, x through it, y
;along it, and which tile it is: how much it leans along and across, and how
;much of it is white
(defun pips :vec3 (:vec3 at :float tile)
	(defq upper (> (:y at) 0.0) many (int (* 6.999 (lattice3 (vec3 tile (if upper 3.0 11.0) 5.0))))
		on (vec2 (- (abs (:y at)) pip_half) (:z at)) which (clamp (floor (+ (/ on pip_apart) 0.5)) -1.0 1.0)
		from (- on (* which pip_apart)) off (length from) along (if upper 1.0 -1.0))
	(if (and (< off (+ pip_big pip_soft)) (pip-there which many))
		(return (vec3 (* (/ pip_steep pip_big) from (vec2 (- along) -1.0)) (ease (+ pip_big pip_soft) (- pip_big pip_soft) off))))
	(if (and (< (abs (:y at)) pip_line) (< (abs (:z at)) pip_line_long))
		(return (vec3 (* -1.0 (/ pip_steep pip_line) (:y at)) 0.0 0.6)))
	(vec3 0.0))

;a car's paint: how fine its flakes are, how far off they are lost, and how much of its
;colour is under the coat
(defconst flake_fine 35.0 flake_far 110.0 coat_under 0.75)

;a material of the palette: how big a grain of 1 is, how thick one that light goes on in is for that to
;be mostly lost, by how much of it does, and how much of it there is
(defconst grain_big 4.0 within_least 1.6 within_more 7.2 within_bright 0.45)

;what is seen by a place on the screen, -1 to 1 each way
(defun seen-at :vec3 (:vec2 on :int meets_now)
	(defq side_on (+ (* (:x on) (:x spread) right) (* (:y on) (:y spread) up)) way (if (/= parallel 0) forward (normalize (+ forward side_on)))
		from (if (/= parallel 0) (+ eye side_on) eye) gone 0.0 seen (vec3 0.0) left (vec3 1.0) mirrored 0)
	;the ray from the eye, on through any glass, and on from each mirror it
	;meets: left is how much of what it comes to next is seen
	;what is only glimpsed, in the side of glass or at the end of it all, is in a round of its own, so there is one
	;place that it is asked for: what is owed, where from and which way. A round past the most has only what is beyond
	(defq owed (vec3 0.0) owed_from from owed_way way owed_gone 0.0 b 0 ends :nil)
	(for (r 0 +lit_rounds_most)
		(defq owes (> (max (:x owed) (max (:y owed) (:z owed))) 0.0) past (>= b +lit_meets_most))
		(if (and (>= b meets_now) (not past)) (setq ends :t))
		(if (or owes ends)
			(progn
				(setq seen (+ seen (* (if owes owed left) (glimpse (if owes owed_from from) (if owes owed_way way) (- far (if owes owed_gone gone)) (if owes owed_gone gone)))))
				(if owes (setq owed (vec3 0.0))
					(progn
						(setq left (vec3 0.0))
						(break))))
			(progn
				(defq most (- far gone) met (vec2 -1.0 -1.0))
				(if (not past) (setq met (nest-met from way most :nil)))
				(defq none (< (:y met) 0.0) along (if none most (:x met)) mist (mist-at (+ gone along)) air (vec3 0.0))
				(if (and (/= look +vox_look_plain) (not past)) (setq seen (+ seen (* left (halos from way along gone)))))
				(if (or none (> mist 0.001)) (setq air (beyond way)))
				(when none
					(setq seen (+ seen (* left (mix air (:xyz backdrop) (if (= b 0) (:w backdrop) 0.0)))) left (vec3 0.0))
					(break))
				(setq b (+ b 1))
				(setq gone (+ gone along))
				(defq p (+ from (* way along)) at (int (:y met)) turn (nest-four (+ at +nest_thing_turn_w)) is (nest-stuff p at)
					;a window that is back from its front, or a side of the opening of it
					face (nest-out p at) sunk (set-back is p face way gone) which (int (+ (:y sunk) 0.5))
					own (own-of is p (elem-get nest_rows (+ at +nest_thing_own))) of (if (> which 1) (front-wall is) (worked is p)) stuff (stuff-of of +vox_row_shade) more (stuff-of of +vox_row_light) awake (wake-of own more) glow (* awake (:z more)) finish (as-byte (:x more))
					;a lit window that is out is as any other is
					tone (if (= of +vox_mat_window_lit) (mix (:xyz (stuff-of +vox_mat_window +vox_row_shade)) (:xyz stuff) awake) (:xyz stuff)) shines (if (= look +vox_look_plain) 0 (as-byte (:w stuff)))
					mirrors (/ (float (logand shines +vox_shine_low)) (float +vox_shine_low)) gloss (float (>> shines (- +vox_gloss_at +vox_mirrors_at)))
					;what mirrors most of what is about it is a metal, its colour in it
					metal (clamp (- (* 5.0 mirrors) 1.75) 0.0 1.0)
					;of the palette's, which kind it is, else none of them
					kind (if (>= of +vox_mat_own_first) (as-byte (:w (stuff-of of +vox_row_two))) -1) within_it 0.0
					s face off (+ clear_of (* clear_more gone)) behind (+ (dot way s) 0.02))
				;never seen from behind, as an edge of it may be
				(if (> behind 0.0) (setq s (normalize (- s (* way behind 1.02)))))
				(when (> which 0)
					(cond
						((= which 3) (setq s (vec3 0.0 (if (> (:y way) 0.0) -1.0 1.0) 0.0)))
						((= which 2) (setq s (if (> (abs (:x face)) (abs (:z face))) (vec3 0.0 0.0 (if (> (:z way) 0.0) -1.0 1.0)) (vec3 (if (> (:x way) 0.0) -1.0 1.0) 0.0 0.0))))))
				;what is cut is as the facet there is
				(when (= kind +material_cut)
					(setq s (quatw-turn turn (material-facet (quatw-back turn s))))
					(if (> (dot way s) -0.02) (setq s face)))
				;how much it mirrors, more the flatter it is looked along
				(defq flat_on (clamp (- (dot way s)) 0.0 1.0)
					shine (if (= mirrors 0.0) 0.0 (mix mirrors 1.0 (* (min 1.0 (+ 0.5 (* 2.0 mirrors))) (pow (- 1.0 flat_on) 5.0)))))
				(cond
					((/= (logand finish +vox_finish_clear) 0)
						;glass: a glimpse of what it mirrors, more of that the flatter it
						;is looked along, the sun in it, and on through it, tinted
						(defq slow (slow-of of) flat (/ (- slow 1.0) (+ slow 1.0)) least (if (> slow 0.0) (* flat flat) 0.04)
							back (+ least (* (- 1.0 least) (pow (- 1.0 (max 0.02 flat_on)) 5.0))) glance (reflect way s) out_at (+ p (* s off)))
						(if (and (> (* back (max (:x left) (max (:y left) (:z left)))) 0.03) (/= look +vox_look_plain))
							(setq owed (* left back) owed_from out_at owed_way glance owed_gone gone))
						(if (and (> beam_big 0.0) (> (:x beam) 0.0)) (setq seen (+ seen (* left beam 0.8 (pow (max (dot glance (normalize (- beam_at p))) 0.0) 700.0)))))
						(setq seen (+ seen (* left light 0.8 (pow (max (dot glance sun) 0.0) 700.0)))
							left (* left pane_clear (- 1.0 back)))
						;bent as it goes in, on in it, turned back by each side it meets too much along,
						;and bent as it comes out. A pane is gone through the once, as it came
						(defq solid (> slow 0.0) in_way way in_at p thick 0.0 side s out_side s
							turned_most (if (= (int (elem-get nest_shapes (+ (int (elem-get nest_rows (+ at +nest_thing_shape))) +nest_shape_by))) +nest_by_steps) (if (< turns_deep solid_turns_felt) turns_deep solid_turns_felt) turns_deep))
						(if solid (setq in_way (:xyz (bent-into way s (/ 1.0 slow)))) (setq turned_most 1))
						(for (n 0 +lit_turns_most)
							(if (>= n turned_most) (break))
							(defq inside (nest-leaves in_at in_way at))
							(setq in_at (+ in_at (* in_way inside)) thick (+ thick inside))
							(if (not solid) (break))
							(setq out_side (nest-out in_at at) side out_side)
							(when (= kind +material_cut)
								(setq side (quatw-turn turn (material-facet (quatw-back turn side))))
								(if (< (dot in_way side) 0.02) (setq side out_side)))
							(defq out_way (bent-into in_way (- side) slow))
							(when (> (:w out_way) 0.0)
								(setq in_way (:xyz out_way))
								(break))
							(setq in_way (reflect in_way side)))
						(if solid
							(setq way in_way from (+ in_at (* out_side off)) gone (+ gone thick) left (* left (deep-tint tone (/ thick (elem-get nest_rows (+ at +nest_thing_big))))))
							(progn
								;from where it is out of that, so that nothing by it is gone past
								(defq over (+ thick pane_past))
								(setq left (* left tone) from (+ p (* way over)) gone (+ gone over)))))
					(:t
						;what is laid on it: by where it is in the thing, or in the world if it is laid so, as one
						;wall goes on from another, and which way that faces
						(defq by_world (> (elem-get nest_rows (+ at +nest_thing_also)) 0.5) lay (if by_world (+ p (* way (:x sunk))) (nest-in p at)))
						(if (not by_world) (setq s (quatw-back turn s)))
						(when (/= (logand finish (logior +vox_finish_panels +vox_finish_clad)) 0)
							(defq in_panel (panelled lay s gone (if (/= (logand finish +vox_finish_clad) 0) clad_big panel_big)))
							(setq s (:xyz in_panel) tone (* tone (:w in_panel))))
						(when (/= (logand finish +vox_finish_grained) 0)
							(defq in_road (grained lay s))
							(setq s (:xyz in_road) tone (* tone (:w in_road))))
						(if (= of +vox_mat_water) (setq s (normalize (- s (rippled lay water_clock)))))
						(when (and (>= of +vox_mat_leafy_first) (<= of +vox_mat_leafy_last))
							;no two trees have the same patch of it
							(defq in_leaves (leafed (+ lay (* own leafy_on)) s))
							(setq s (normalize (- s (* leafy_bend (:xyz in_leaves)))) tone (* tone (mix leafy_deep leafy_high (:w in_leaves)))))
						(when (= of +vox_mat_tyre)
							(defq in_rubber (leafed (* lay (/ leafy_big tyre_big)) s))
							(setq s (normalize (- s (* tyre_bend (:xyz in_rubber)))) tone (* tone (mix tyre_deep tyre_high (:w in_rubber)))))
						(when (and (>= of +vox_mat_velvet_first) (<= of +vox_mat_velvet_last))
							(setq s (normalize (- s (* velvet_bend (:xyz (leafed (* lay (/ leafy_big velvet_big)) s))))) tone (* tone (mix velvet_into velvet_along (pow (- 1.0 flat_on) 2.0)))))
						(when (= kind +material_pearl)
							(setq tone (* tone (mix (mix pearl_green pearl_rose (ease 0.1 0.5 flat_on)) (vec3 1.0) (ease 0.2 0.6 flat_on)))))
						(when (= of +vox_mat_pearl)
							(setq tone (* tone (mix (mix pearl_green pearl_rose (ease 0.05 0.45 flat_on)) (vec3 1.0) (ease 0.35 0.9 flat_on)))))
						(when (>= kind 0)
							;out of the one block, whatever its shape
							(defq worked_as (stuff-of of +vox_row_worked) in_grain (/ lay grain_big)
								made (material-at kind tone (:xyz (stuff-of of +vox_row_two)) in_grain (/ (float (as-byte (:z worked_as))) (float +material_grain_1)) (:y worked_as) own))
							(setq tone (:xyz made) within_it (:x worked_as) s (material-worked kind in_grain s)))
						;wood is of both
						(defq stony (/= (logand finish +vox_finish_veined) 0) in_courses (/= (logand finish (logior +vox_finish_bricks +vox_finish_slabs)) 0))
						(cond
							((and stony in_courses) (setq tone (wooded lay s tone finish)))
							(stony (setq tone (veined lay s tone)))
							(in_courses (setq tone (walled lay s tone finish))))
						(when (= of +vox_mat_chequer)
							(defq block (floor (/ lay chequer_big)))
							(if (< (mod (+ (:x block) (:y block) (:z block)) 2.0) 0.5) (setq tone (:xyz (stuff-of +vox_mat_white +vox_row_shade)))))
						(when (= of +vox_mat_lined)
							(defq line (mod (+ (abs lay) (* 0.5 lined_apart)) lined_apart))
							(if (< (min (:x line) (min (:y line) (:z line))) lined_wide) (setq tone (:xyz (stuff-of +vox_mat_white +vox_row_shade)))))
						;no two stones of a wall are quite alike
						(if (and (>= of +vox_mat_loose_first) (<= of +vox_mat_loose_last)) (setq tone (* tone (+ 0.78 (* 0.4 (lattice3 (vec3 own 2.0 9.0)))))))
						(when (and (>= of +vox_mat_domino_first) (and (<= of +vox_mat_domino_last) (> (abs (:x s)) 0.9)))
							(defq dots (pips lay own))
							(setq s (normalize (+ s (vec3 0.0 (:x dots) (:y dots)))) tone (mix tone pip_tone (:z dots))))
						(if (not by_world) (setq s (quatw-turn turn s)))
						(if (and (>= kind 0) (> (dot way s) -0.02)) (setq s face))
						(defq out_at (+ p (* (if (> which 0) face s) off)) own_to (- beam_at out_at) own_d (max (length own_to) 0.001) own_dir (/ own_to own_d)
							strong (if (and (/= look +vox_look_plain) (> (dot s own_dir) 0.0)) (beam-strong own_dir own_d) 0.0)
							facing (* (:w sunk) (max (dot s sun) 0.0)) bare (vec3 (if (> facing 0.0) 1.0 0.0)) own_through (vec3 1.0))
						;the sun, then the eye's own lamp if it is wide, by the one call
						(when (and (/= look +vox_look_unshaded) (/= look +vox_look_plain))
							(for (k 0 2)
								(defq its_sun (= k 0))
								(when (if its_sun (> facing 0.0) (and (> strong 0.0) (> beam_big 0.0)))
									(defq comes (sun-to out_at (if its_sun (normalize sun) own_dir) (if its_sun shade_far (max 0.0 (- own_d beam_big))) (if its_sun sun_wide (/ beam_big own_d))))
									(if its_sun (setq bare comes) (setq own_through comes)))))
						(defq lit (lit-at out_at s (if (> which 0) face s) (:z sunk) facing bare) tint (mix (vec3 1.0) tone metal) out (* tone (- 1.0 shine) (- 1.0 (* 0.5 within_it)) (:xyz lit)) glance (reflect way s))
						;the sun itself in it, smaller and brighter the glossier it is
						(cond
							((and (>= of +vox_mat_coat_first) (<= of +vox_mat_coat_last))
								;what its coat mirrors is seen by the ray that goes on
								(setq out (+ (* out coat_under) (coat-seen tone light (vec3 0.0) (* lay flake_fine) 0.0 (max (dot glance sun) 0.0)
									(* (:w lit) (max (dot s sun) 0.0)) (- 1.0 (ease (* 0.4 flake_far) flake_far gone))))))
							((> gloss 0.5)
								(setq out (+ out (* light tint (:w lit) (* gloss gloss 0.006) (pow (max (dot glance sun) 0.0) (pow 2.0 (+ 1.5 (* 0.5 gloss)))))))))
						(when (/= look +vox_look_plain)
							(defq matt (* tone (- 1.0 shine)))
							(setq out (+ out (lamps-at out_at s glance matt tint gloss own_dir own_d strong own_through))))
						;what glows is seen by its own light, and what glows most is white hot
						;where it is seen straight on
						(setq out (+ out (* (mix tone (vec3 1.0) (* (ease 0.7 1.0 glow) (pow flat_on 2.0))) glow 1.3 (bright-of of))))
						(when (> within_it 0.0)
							;what goes on in it from the sun and comes out here, by how thick it is that way
							(setq out (+ out (* tone light within_it within_bright (exp (/ (nest-leaves (- p (* face off)) (normalize sun) at) (- (+ within_least (* within_more within_it within_it)))))))))
						(if (> mist 0.001) (setq out (mix out air mist)))
						(setq seen (+ seen (* left out)) left (* left shine (- 1.0 mist) (mix (vec3 1.0) tone (if (and (>= kind +material_metallic_first) (<= kind +material_metallic_last)) 1.0 (* 0.5 metal))))
							way glance from out_at mirrored (+ mirrored 1))
						;what is left is too little to look for, the air there will do
						(defq still (max (:x left) (max (:y left) (:z left))))
						(cond
							((< still (if (>= kind 0) faint_own faint)) (setq b +lit_meets_most))
							((or (>= mirrored mirrors_deep) (or (< still dim) (> gone mirror_far))) (setq ends :t))))))))
	(min seen (vec3 1.0)))

;a number of a pixel, 0 to 1, as if by chance, and two that go on evenly from it, ray after ray
(defun pixel-chance :float (:vec2 at)
	(fract (* 52.9829 (fract (+ (* 0.0671 (:x at)) (* 0.0058 (:y at)))))))

(defun pixel-evenly :vec2 (:float n from)
	(fract (+ (vec2 from (* from 7.13)) (* n (vec2 "0.7548776662" "0.5698402910")))))

;how unlike a place in the frame is, as the eye has it
(defun unlike :float (:vec2 uv :vec3 here)
	(abs (dot (- (:xyz (texture frame uv)) here) (vec3 0.3 0.59 0.11))))

(defun main :vec4 (:vec2 frag)
	(defq seen (vec3 0.0) first 0 before (vec3 0.0) share 0.0 still :nil rays edge_rays)
	(when (/= drawing +vox_drawn_frame)
		(defq had (:xyz (texture frame (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))))) rays_had (float still_had))
		(if (= drawing +vox_drawn_shown) (return (vec4 had 1.0)))
		(setq before had share rays_had still :t rays 0))
	(when (> rays 0)
		;the place in a picture of the place on the screen, y down in a picture. What is no
		;edge is as it was
		(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))) across (vec2 (:x pixel) 0.0) down (vec2 0.0 (:y pixel)))
		(setq seen (:xyz (texture frame uv)) first 1)
		(if (< (max (max (unlike (- uv across) seen) (unlike (+ uv across) seen)) (max (unlike (- uv down) seen) (unlike (+ uv down) seen))) edge_least)
			(return (vec4 seen 1.0))))
	(for (n 0 +lit_rays_most)
		(if (> n rays) (break))
		(when (>= n first)
			;the first by the middle, the rest evenly round it, and of a picture held still the one by chance
			(defq round (* edge_turn (/ (+ (float n) edge_from) (max 1.0 (float edge_rays)))))
			(setq seen (+ seen (seen-at (+ screen (* pixel (if still (- (* 2.0 (pixel-evenly share (pixel-chance frag))) 1.0) (* (if (= n 0) 0.0 edge_reach) (vec2 (cos round) (sin round))))))
				(if (= n 0) meets_deep meets_edge))))))
	;held still it is the mean of all there were, a little to each side by chance, so that what is less than a step of a byte is not lost
	(if still (return (vec4 (+ (mix before seen (/ 1.0 (+ (min share still_most) 1.0))) (* 0.0039 (- (pixel-chance (+ frag share)) 0.5))) 1.0)))
	(vec4 (/ seen (float (+ rays 1))) 1.0))
