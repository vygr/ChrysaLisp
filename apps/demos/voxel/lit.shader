;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a frame of it, a pixel shader, all of the picture by the one
; square, lib/gpu/shaders/sky_vertex.shader: a ray from the eye to the
; voxel it meets, one from there to the sun, and what is about it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/nest.shader")
(import "lib/gpu/shaders/noise.shader")
(import "./march.shader")
(import "./given.shader")
(import "./space.shader")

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

;how many things a ray meets, glass and mirrors all but the last, and how many
;of them may be mirrors
(defconst meets 10 bounces 3)

;how far off what is smooth a ray from it starts, clear of it
(defconst clear_of 0.3
	;the least of what a mirror shows that is worth a ray of its own
	faint 0.08
	;below how much of it what is in a mirror is seen by a glimpse alone, as
	;what is in the last of them always is
	dim 0.25
	;how far off a cell that is split is seen to be, voxels, its own then too
	;small to tell, and how far from a place the shade of one is
	split_far 512.0 split_shade 96.0
	;how far off a thing can be and still shade a place, voxels, less and
	;less of it from a bit over half of that on. A ray to the sun goes round
	;the cube as any does, so its edges are nowhere to be seen
	shade_far 512.0)

;the eye, voxels, in the cube, its ways, the way to the sun and its light,
;the air far off, level and overhead
(definput :vec3 eye forward right up sun light haze above)
;how wide and high the frame is at a distance of 1
(definput :vec2 spread)
;the craft's own lamp: where it hangs, the way it shines, and its light, none
;if it is off
(definput :vec3 beam_at beam_way beam)
;how far is seen, all of it air by then, and what is drawn, a +vox_look
(definput :float far)
(definput :int look)
;how dark it is, 0 by day to 1 by night
(definput :float night)
;what is about the world, a +vox_sky; and of space, the planet and its look,
;./space.shader
(definput :int about)
;which ways the world ends, the bits of +vox_ends
(definput :int ends)
(definput :vec3 planet pole meridian air_blue air_red)
;how big a voxel is each way, 1 the way it is least, and how many of them
;there are to 1 each way. A place is in voxels. A way is a true one, and so are
;how far a thing is along it, how a place faces and how a light falls off: only
;as a ray sets out is its way made one in voxels, by to_voxels, and what is
;met by that is as far off as it truly is
(definput :vec3 voxel_size to_voxels)
(definput :vec2 sky_pixels planet_pixels)
(definput :float cloud_clock)
(definput :vec4 storm0 storm1 storm2)

(defvarying :vec2 screen)

;how far it is, truly, through one voxel, a way
(defun through-one :float (:vec3 way)
	(/ 1.0 (length (* way to_voxels))))

;what is seen a way that nothing is in: the air, and the sun in it, or space
(defun beyond :vec3 (:vec3 way)
	(if (= about +vox_sky_space)
		(return (space-at way sun planet pole meridian sky_pixels planet_pixels cloud_clock storm0 storm1 storm2 air_blue air_red)))
	(+ (mix haze above (pow (clamp (+ 0.5 (* 0.5 (:y way))) 0.0 1.0) 1.5))
		(* light 0.35 (pow (max (dot way sun) 0.0) 24.0))))

;how far a ray goes that is asked to go so far: round the cube and round, or
;to where it leaves the world
(defun as-far :float (:vec3 from way :float most)
	(if (= ends 0) most (min most (way-out from (* way to_voxels) (float +vox_side) ends))))

;what moves is there the once, as near the eye as it comes, not in each cube
;a place goes round to: a place as it is nearest the eye too, all ways the
;same to a step
(defun home :vec3 (:vec3 p)
	(* (round-to p eye (float +vox_side) ends) voxel_size))

;a place on one of them, as near that as it comes, as one that falls away from
;the eye may be further off than half the cube
(defun home-by :vec3 (:vec3 p :int at)
	(* (round-to p (/ (:xyz (nest-four at)) voxel_size) (float +vox_side) ends) voxel_size))

;which of them a ray met, on from this, in place of if it met a voxel that is split
(defconst thing_from 3.0)

;what a ray meets that is asked to go so far, (march), or no further than the
;world does: what begins at a wall and goes out meets nothing. near is how
;far cells that are split are gone into
(defun met-by :vec4 (:vec3 from way :float most :bool fine :float by near)
	(if (<= most 0.0) (return (vec4 0.0 (float +vox_face_none) 0.0 0.0)))
	(defq got (march from (* way to_voxels) most fine by ends near)
		thing (nest-met (home from) way (if (= (:w got) 0.0) most (:x got)) :nil))
	(if (< (:y thing) 0.0) got (vec4 (:x thing) (float +vox_face_within) (:z got) (+ thing_from (:y thing)))))

;what of a thing's a place is, by its number: a +vox_mat
(defun thing-of :int (:vec3 p :float which)
	(defq at (nest-thing (int (+ which 0.5))))
	(int (:y (shape-at (nest-in (home-by p at) at) (int (elem-get nest_rows (+ at +nest_thing_shape)))))))

;1 for a voxel at a place that goes round the cube, but for the ways the world
;ends, else 0; one half as big if split, by its number. Of what is round only
;one whose middle is in it, as there are more, for a ray to look in
(defun there :float (:vec3 v :bool split)
	(defq mid (if split (/ (+ v 0.5) (float +vox_split)) (+ v 0.5)) x (int (:x v)) y (int (:y v)) z (int (:z v)) how 0 kept (vec4 0.0 0.0 0.0 -1.0))
	(if (and (/= ends 0) (out-of mid (float +vox_side) ends)) (return 0.0))
	(if split
		(progn
			(setq x (logand x +vox_split_low) y (logand y +vox_split_low) z (logand z +vox_split_low))
			(if (not (split-solid x y z)) (return 0.0))
			(defq cell (cell-of (>> x 1) (>> y 1) (>> z 1)) rest_at (elem-get tree (+ cell 1)))
			(setq how (how-of (split-head cell x y z)))
			(if (/= (logand rest_at +vox_has_split) 0)
				(setq kept (vec4 (* (floor (/ mid (float +vox_cell))) (float +vox_cell)) (float (logand rest_at +vox_place_low))))))
		(progn
			(setq x (logand x +vox_low) y (logand y +vox_low) z (logand z +vox_low))
			(if (not (solid x y z)) (return 0.0))
			(setq how (how-of (head-of x y z)))))
	(if (and (= (logand how +vox_is_cut) +vox_is_smooth) (> (off-at mid ends how kept) skin)) 0.0 1.0))

;how shut in the corner of a face is, by the two voxels beside it and the
;one across it, 0 open to 3
(defun corner :float (:float a b c)
	(if (> (+ a b) 1.5) 3.0 (+ a b c)))

;how open a place on a face is, 1 all of it: each corner by the voxels that
;stand over it, and blended across the face. v is the voxel in front of the
;face, across and along the ways of it, at how far over it
(defun open-at :float (:vec3 v across along :vec2 at :bool split)
	(defq a0 (there (- v across) split) a1 (there (+ v across) split) b0 (there (- v along) split) b1 (there (+ v along) split)
		c00 (corner a0 b0 (there (- v across along) split)) c10 (corner a1 b0 (there (- (+ v across) along) split))
		c01 (corner a0 b1 (there (+ (- v across) along) split)) c11 (corner a1 b1 (there (+ v across along) split)))
	(- 1.0 (* 0.24 (mix (mix c00 c10 (:x at)) (mix c01 c11 (:x at)) (:y at)))))

;how open a place that is smooth is, by how far off all surfaces two
;places over it are: as far as they are over it, if nothing else is near
(defun open-over :float (:vec3 p s)
	;how far off in voxels is by their own way out of a surface, not by s
	(defq on (* s to_voxels) far_one (length (* s voxel_size)))
	(- 1.0 (* 0.45 (clamp (- 1.0 (/ (* far_one (dist-at (+ p (* on 6.0)) ends)) 6.0)) 0.0 1.0))
		(* 0.4 (clamp (- 1.0 (/ (* far_one (dist-at (+ p (* on 15.0)) ends)) 15.0)) 0.0 1.0))))

;a row of what an attribute is of
(defun stuff-of :vec4 (:int of row)
	(texture colours (/ (+ (vec2 (float of) (float row)) 0.5) (vec2 (float +vox_mats) (float +vox_row_size)))))

;what a voxel at a place is of, one that is there; one half as big if split
(defun of-at :int (:vec3 v :bool split)
	(when split
		(defq hx (logand (int (:x v)) +vox_split_low) hy (logand (int (:y v)) +vox_split_low) hz (logand (int (:z v)) +vox_split_low)
			cell (cell-of (>> hx 1) (>> hy 1) (>> hz 1)) half_head (split-head cell hx hy hz))
		(return (if (split-inked cell hx hy hz) (ink-of half_head) (paper-of half_head))))
	(defq x (logand (int (:x v)) +vox_low) y (logand (int (:y v)) +vox_low) z (logand (int (:z v)) +vox_low) head (head-of x y z))
	(if (inked x y z) (ink-of head) (paper-of head)))

;which of a cell's two a place on what is smooth is of, by all eight voxels
;round it, the nearer one is the more it says, so where the two meet goes
;between the voxels and not round them
(defun of-round :int (:vec3 p :int paper ink :bool split)
	(defq q (- (if split (* p (float +vox_split)) p) 0.5) i (floor q) f (- q i) more 0.0)
	(for (n 0 8)
		(defq o (vec3 (float (logand n 1)) (float (logand (>> n 1) 1)) (float (>> n 2))) w (mix (- 1.0 f) f o)
			much (* (:x w) (:y w) (:z w)) of (of-at (+ i o) split))
		(cond ((= of ink) (setq more (+ more much))) ((= of paper) (setq more (- more much)))))
	(if (> more 0.0) ink paper))

(defun finish-of :int (:int of)
	(as-byte (:x (stuff-of of +vox_row_light))))

;how much of its light what is at a place has, by its second row: all of it,
;or, of what is on only by night, as much as has come on. A tower's floors
;go two by two, of brick, or three by three, all round it, so no window is
;lit in part
(defconst wake_wide (float (* +vox_plot +vox_fine)) wake_high (float (* 2 +vox_brick_floor +vox_fine)) wake_from (float (* +vox_ground +vox_fine)))

(defun wake-of :float (:vec3 at :vec4 more)
	(if (= (logand (as-byte (:x more)) +vox_finish_nightly) 0) (return 1.0))
	(woken night (lattice3 (floor (/ (- (mod (+ at (vec3 (* 0.5 wake_wide) 0.0 (* 0.5 wake_wide))) (float +vox_side)) (vec3 0.0 wake_from 0.0)) (vec3 wake_wide wake_high wake_wide))))))

;how thick a pane of glass is, voxels, how much of a light comes through one,
;and the most of them a ray goes through
(defconst pane_thick 4.0 pane_clear 0.92 panes_most 6)

;how much of a light so far off comes to a place, by way of any glass, its
;colour that of the glass. That of the sun is less and less in the way from a
;bit over half of most on, if it fades. Nothing is in its way out of the world
(defun light-to :vec3 (:vec3 from way :float most :bool fades)
	(defq at from gone 0.0 out (vec3 1.0) most_in (as-far from way most) on (* way to_voxels) over (* (+ pane_thick 1.0) (through-one way)))
	(for (n 0 panes_most)
		(defq met (met-by at way (- most_in gone) :t (float +vox_face_none) split_shade))
		(if (= (:w met) 0.0) (return out))
		(setq gone (+ gone (:x met)))
		(defq of (if (< (:w met) thing_from) (of-at (floor (+ at (* on (+ (:x met) 0.01)))) :nil) (thing-of (+ at (* on (:x met))) (- (:w met) thing_from))))
		(if (= (logand (finish-of of) +vox_finish_clear) 0)
			(return (if fades (* out (ease (* 0.6 most) most gone)) (vec3 0.0))))
		(setq out (* out pane_clear (:xyz (stuff-of of +vox_row_shade))) at (+ at (* on (+ (:x met) over))) gone (+ gone over))
		(if (>= gone most) (return out)))
	(vec3 0.0))

;how a place on a voxel is lit: p there, n its face, s its way out, v the
;voxel, q that in the cube, off how far off it a ray starts, which face, and
;how open it is if that is known, else below 0. And how much of the sun
;comes to it, 0 to 1
(defun lit-at :vec4 (:vec3 p n s v q :float off face openness :bool split)
	(defq facing (max (dot s sun) 0.0) open 1.0 bare (vec3 (if (> facing 0.0) 1.0 0.0)))
	(when (and (> facing 0.0) (/= look +vox_look_unshaded) (/= look +vox_look_plain))
		(defq at (+ (- p v) q (* s off)) most (as-far at sun shade_far))
		(setq bare (light-to at sun most (>= most shade_far))))
	(when (and (/= look +vox_look_unoccluded) (/= look +vox_look_plain))
		;of a cell that is split the voxels beside it are half as big too
		(defq own (if split (floor (* (- p (* n 0.25)) (float +vox_split))) v) in (- (if split (* p (float +vox_split)) p) own))
		(setq open (cond
			((>= openness 0.0) openness)
			((is-kind face +vox_face_x) (open-at (+ own n) (vec3 0.0 1.0 0.0) (vec3 0.0 0.0 1.0) (:yz in) split))
			((is-kind face +vox_face_y) (open-at (+ own n) (vec3 1.0 0.0 0.0) (vec3 0.0 0.0 1.0) (:xz in) split))
			((is-kind face +vox_face_z) (open-at (+ own n) (vec3 1.0 0.0 0.0) (vec3 0.0 1.0 0.0) (:xy in) split))
			(:t 1.0))))
	(vec4 (+ (* light facing bare) (* (mix (* haze 0.55) (mix above haze 0.5) (+ 0.5 (* 0.5 (:y s)))) 0.7 open)) (max (:x bare) (max (:y bare) (:z bare)))))

;the least of a lamp's light that is worth a ray
(defconst lamp_least 0.04
	;how far the craft's own lamp reaches, voxels, and how much of the way it
	;shines a place has to be to be in it at all, and in the full of it
	beam_reach 480.0 beam_edge 0.88 beam_full 0.975)

;what the craft's own lamp lights a place by, as (lamps-at): p the place from
;the eye on, at that in the cube, where the ray back to the lamp starts
(defun beam-on :vec3 (:vec3 p at s glance tone tint :float gloss)
	(defq to (* (- beam_at p) voxel_size) d (max (length to) 0.001) dir (/ to d)
		fade (max 0.0 (- 1.0 (/ (* d d) (* beam_reach beam_reach))))
		strong (* fade (ease beam_edge beam_full (- (dot dir beam_way)))))
	(if (or (<= (* strong (:x beam)) 0.0) (<= (dot s dir) 0.0)) (return (vec3 0.0)))
	(defq through (vec3 1.0))
	(if (/= look +vox_look_unshaded) (setq through (light-to at dir (- d 1.0) :nil)))
	(* strong beam through (given-back dir s glance tone tint gloss)))

;the lamp of a room, an int, ./lamp.shader, any room, they go round the cube
(defun lamp-in :vec4 (:vec3 room)
	(texture lamps (/ (+ (vec2 (float (logior (logand (int (:x room)) +vox_lamps_low) (<< (logand (int (:z room)) +vox_lamps_low) +vox_lamps_bits)))
		(float (logand (int (:y room)) +vox_lamps_low))) 0.5) (vec2 (float +vox_lamps_wide) (float +vox_lamps)))))

;its int again, but for what it is of, and where it hangs
(defun lamp-shape :int (:vec4 lamp)
	(logior (as-byte (:z lamp)) (<< (as-byte (:y lamp)) +vox_lamp_y_at) (<< (as-byte (:x lamp)) +vox_lamp_z_at)))

(defun lamp-where :vec3 (:vec3 room :vec4 lamp)
	(+ (* room (float +vox_lamp_room)) (lamp-hung (lamp-shape lamp))))

;how bright the air glows round a lamp, a small one less, and how near it is all of that; and
;the most rooms a ray may go through
(defconst
	;how near a lamp nothing is asked to be in its light: what holds it is there,
	;and would be thrown all over the floor, every nick of it
	lamp_clear 9.0)
(defconst halo_bright 4.0 halo_near 16.0 rooms_most 24)

;the air that glows round the lamps a ray goes by, so far along it: the light
;falls off by the square of how far from the lamp it is, to none at
;+vox_lamp_halo, and all of that along the ray has a sum that is known. The
;air a lamp lights is all in its own room, so it is a look at each room the
;ray goes through. gone is how far the eye's ray had come before this, by
;mirrors: it is lost in the air as all else is
(defun halos :vec3 (:vec3 from way :float along gone)
	(defq d (no-zero (* way to_voxels) slight)
		on (walls-on d)
		room (floor (/ from (float +vox_lamp_room))) out (vec3 0.0) big (* (float +vox_lamp_halo) (float +vox_lamp_halo)))
	(for (i 0 rooms_most)
		(defq lamp (lamp-in room) of (as-byte (:w lamp)))
		(when (/= of 0)
			(defq to (* (- (lamp-where room lamp) from) voxel_size) mid (dot to way) off (- (dot to to) (* mid mid)))
			(when (< off big)
				;in and out of it, from its middle
				(defq half (sqrt (- big off)) in (- (max 0.0 (- mid half)) mid) end (- (min along (+ mid half)) mid) near (sqrt (+ off halo_near)))
				(if (> end in)
					(setq out (+ out (* (:xyz (stuff-of of +vox_row_shade)) (wake-of (lamp-where room lamp) (stuff-of of +vox_row_light)) (/ (lamp-size (lamp-shape lamp)) (float +vox_lamp_big)) (- 1.0 (pow (clamp (/ (+ gone mid) far) 0.0 1.0) 8.0))
						(max 0.0 (- (/ (- (atan2 end near) (atan2 in near)) near) (/ (- end in) (+ big halo_near))))))))))
		;the next room, by the wall of this it comes to first
		(defq t (/ (- (* (+ room on) (float +vox_lamp_room)) from) d) next (min (:x t) (min (:y t) (:z t))))
		(if (> next along) (break))
		(cond
			((= next (:x t)) (setq room (+ room (vec3 (- (* 2.0 (:x on)) 1.0) 0.0 0.0))))
			((= next (:y t)) (setq room (+ room (vec3 0.0 (- (* 2.0 (:y on)) 1.0) 0.0))))
			(:t (setq room (+ room (vec3 0.0 0.0 (- (* 2.0 (:z on)) 1.0)))))))
	(* out halo_bright))

;what the lamps about a place light it by: the place in the cube, its way out,
;the way it mirrors the eye, its own colour, that of a glint in it, and how
;glossy it is. Its room and those all round it may have one each that reaches
;it, and each of those has a ray of its own
(defun lamps-at :vec3 (:vec3 at s glance tone tint :float gloss)
	(defq room (floor (/ at (float +vox_lamp_room))) out (vec3 0.0) reach (float +vox_lamp_reach))
	(for (x 0 3) (for (y 0 3) (for (z 0 3)
		(defq there_room (+ room (vec3 (float (- x 1)) (float (- y 1)) (float (- z 1))))
			lamp (lamp-in there_room) of (as-byte (:w lamp)))
		;none past a wall the world ends at, that is a lamp of the other side
		(when (and (/= of 0) (or (= ends 0) (not (out-of (lamp-where there_room lamp) (float +vox_side) ends))))
			(defq hung (lamp-where there_room lamp) to (* (- hung at) voxel_size)
				d (length to) dir (/ to d) facing (dot s dir) size (lamp-edge (* dir to_voxels) (lamp-shape lamp)))
			;less the further, none at its reach, and what is next to none is none
			(defq fade (max 0.0 (- 1.0 (/ (* d d) (* reach reach))))
				strong (- (/ (* 1.4 fade fade (wake-of hung (stuff-of of +vox_row_light)) (/ (float (as-byte (:y (stuff-of of +vox_row_light)))) (float +vox_strong_1))) (+ 0.2 (/ (* d d) 1600.0))) lamp_least))
			(when (and (> strong 0.0) (> facing 0.0) (> d size))
				(defq through (vec3 1.0))
				(if (/= look +vox_look_unshaded) (setq through (light-to at dir (- d size lamp_clear) :nil)))
				(if (> (max (:x through) (max (:y through) (:z through))) 0.0)
					(setq out (+ out (* strong through (:xyz (stuff-of of +vox_row_shade)) (given-back dir s glance tone tint gloss))))))))))
	out)

;what the air has of what is that far off: next to none for most of the way,
;then all of it at far. In space, none
(defun mist-at :float (:float gone)
	(if (= about +vox_sky_space) 0.0 (pow (min 1.0 (/ gone far)) 8.0)))

;what is seen by the way in what mirrors only a little: what is there, by its
;own colour and what light is all about, with no shadows and no lamps looked for
(defun glimpse :vec3 (:vec3 from way :float most gone)
	(defq met (met-by from way most :t (float +vox_face_none) 0.0))
	(if (= (:w met) 0.0) (return (+ (beyond way) (halos from way most gone))))
	(defq on (+ from (* way to_voxels (+ (:x met) 0.01))) of (if (< (:w met) thing_from) (of-at (floor on) :nil) (thing-of on (- (:w met) thing_from))) more (stuff-of of +vox_row_light) glow (* (wake-of on more) (:z more)))
	(+ (mix (* (:xyz (stuff-of of +vox_row_shade)) (+ (* 0.6 (mix above haze 0.5)) (* 0.2 light) (* glow 1.3))) (beyond way) (mist-at (+ gone (:x met)))) (halos from way (:x met) gone)))

;how big a panel is, voxels, one of a hull and one of a tower's cladding, a
;cell, how much its slopes bend the way out of it, how
;far off it is too small to be seen, and how dark its grooves are
(defconst panel_big 32.0 clad_big (float +vox_cell) panel_bend 1.3 panel_far 700.0 panel_dark 0.45)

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

;how many voxels the sheet of a road's grain is across, and how much its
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

;how many voxels the sheet of veins is across: as all of these it goes into the
;cube so many times and no more, or there is a seam where that goes round. An
;odd many, so pillars a half or a quarter of the cube apart are not all alike
(defconst veins_big (/ (float +vox_side) (float +vox_veins_round)))

;the colour of a place of polished stone: the sheet laid on it each of the
;three ways, the more the way it faces, clouded, and its veins, dark in what
;is light and light in what is dark
(defun veined :vec3 (:vec3 p s tone)
	(defq at (/ p veins_big) seen_veins (by-ways s (texture marble_veins (:zy at)) (texture marble_veins (:xz at)) (texture marble_veins (:xy at)))
		vein (if (> (dot tone (vec3 0.3 0.6 0.1)) 0.3) (* tone 0.4) (mix tone (vec3 0.8 0.78 0.7) 0.6)))
	(mix (* tone (+ 0.72 (* 0.5 (:z seen_veins)))) vein (clamp (+ (* 0.85 (:x seen_veins)) (* 0.5 (:y seen_veins))) 0.0 1.0)))

;how many voxels the sheet of walls is across, eight cells
(defconst walls_big (float +vox_walls_big))

;the colour of a place of a wall, that sheet laid on it as the veins are: each
;brick a little of its own and the mortar between them, or slabs of concrete,
;stained, and the joints of those
(defun walled :vec3 (:vec3 p s tone :int finish)
	(defq at (/ p walls_big) seen_wall (by-ways s (texture wall_sheet (:zy at)) (texture wall_sheet (:xz at)) (texture wall_sheet (:xy at))))
	(if (/= (logand finish +vox_finish_bricks) 0)
		(mix (* tone (+ 0.6 (* 0.8 (:y seen_wall)))) (vec3 0.62 0.59 0.54) (:x seen_wall))
		(* tone (+ 0.3 (* 0.9 (:z seen_wall))))))

;how many voxels the sheet of wood is across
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

(defun main :vec4 (:vec2 frag)
	(defq way (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up)))
		from eye gone 0.0 seen (vec3 0.0) left (vec3 1.0) steps 0.0 mirrored 0 by (float +vox_face_none))
	;from out of the world it is on to the wall it comes in by, if it does
	(when (/= ends 0)
		(defq entered (way-in eye (* way to_voxels) (float +vox_side) ends))
		(when (> (:x entered) 0.0)
			(if (>= (:x entered) (way-out eye (* way to_voxels) (float +vox_side) ends)) (return (vec4 (if (= look +vox_look_steps) (vec3 0.0) (min (beyond way) (vec3 1.0))) 1.0)))
			(setq gone (:x entered) by (:y entered) from (held-in (+ eye (* way to_voxels gone)) (float +vox_side) ends))))
	;the ray from the eye, on through any glass, and on from each mirror it
	;meets: left is how much of what it comes to next is seen
	(for (b 0 meets)
		(defq most (as-far from way (- far gone)) met (met-by from way most (/= look +vox_look_plain) by (- split_far gone)))
		(setq steps (+ steps (:z met)) by (float +vox_face_none))
		(if (/= look +vox_look_plain)
			(setq seen (+ seen (* left (halos from way (if (= (:w met) 0.0) most (:x met)) gone)))))
		(when (= (:w met) 0.0)
			(setq seen (+ seen (* left (beyond way))) left (vec3 0.0))
			(break))
		(setq gone (+ gone (:x met)))
		(defq on (* way to_voxels) p (+ from (* on (:x met))) face (:y met)
			;the face
			n (cond
				((is-kind face +vox_face_x) (vec3 (if (> (:x way) 0.0) -1.0 1.0) 0.0 0.0))
				((is-kind face +vox_face_y) (vec3 0.0 (if (> (:y way) 0.0) -1.0 1.0) 0.0))
				((is-kind face +vox_face_z) (vec3 0.0 0.0 (if (> (:z way) 0.0) -1.0 1.0)))
				(:t (- way)))
			;the voxel, and where that is in the cube
			smooth (is-kind face +vox_face_within) v (floor (if smooth p (- p (* n 0.25)))) q (- v (* (floor (/ v (float +vox_side))) (float +vox_side)))
			;in a cell that is split it is one half as big, and all of it is
			;asked of the one of its eight that is in. A place is a hair out of it,
			;in one beside it that is not split, now and then
			h (floor (* (+ (- (if smooth p (- p (* n 0.25))) v) q) (float +vox_split)))
			hx (logand (int (:x h)) +vox_split_low) hy (logand (int (:y h)) +vox_split_low) hz (logand (int (:z h)) +vox_split_low)
			cell (cell-of (int (:x q)) (int (:y q)) (int (:z q)))
			kept (elem-get tree (+ cell 1)) thing (- (:w met) thing_from) moves (>= thing 0.0) split (and (> (:w met) 1.5) (not moves) (/= (logand kept +vox_has_split) 0))
			head (if split (split-head cell hx hy hz) (elem-get tree cell))
			split_at (vec4 (* (floor (/ v (float +vox_cell))) (float +vox_cell)) (if split (float (logand kept +vox_place_low)) -1.0))
			;its ink or its paper
			paper (paper-of head) ink (ink-of head)
			of (cond (moves (thing-of p thing)) ((= ink paper) paper) (smooth (of-round p paper ink split)) ((if split (split-inked cell hx hy hz) (inked (int (:x q)) (int (:y q)) (int (:z q)))) ink) (:t paper)) stuff (stuff-of of +vox_row_shade) more (stuff-of of +vox_row_light) awake (wake-of (+ q 0.5) more) glow (* awake (:z more)) finish (as-byte (:x more))
			;a lit window that is out is as any other is
			tone (if (= of +vox_mat_window_lit) (mix (:xyz (stuff-of +vox_mat_window +vox_row_shade)) (:xyz stuff) awake) (:xyz stuff)) shines (if (= look +vox_look_plain) 0 (as-byte (:w stuff)))
			mirrors (/ (float (logand shines +vox_shine_low)) (float +vox_shine_low)) gloss (float (>> shines (- +vox_gloss_at +vox_mirrors_at)))
			;what mirrors most of what is about it is a metal, its colour in it
			metal (clamp (- (* 5.0 mirrors) 1.75) 0.0 1.0)
			;the way out of it, its face or as if it were smooth
			lean (cond (moves (vec4 (nest-out (home-by p (nest-thing (int (+ thing 0.5)))) (nest-thing (int (+ thing 0.5)))) 0.0)) (smooth (smooth-at p ends (how-of head) split_at)) (:t (vec4 n 0.0))) s (cond (moves (:xyz lean)) (smooth (normalize (* (:xyz lean) to_voxels))) (:t n))
			;the place may be a little under what is smooth, held to a voxel
			;that is there, and what starts from it is not to
			off (if smooth (+ clear_of (max 0.0 (- (:w lean)))) 0.02)
			;how much it mirrors, more the flatter it is looked along
			flat_on (clamp (- (dot way s)) 0.0 1.0)
			shine (if (= mirrors 0.0) 0.0 (mix mirrors 1.0 (* (min 1.0 (+ 0.5 (* 2.0 mirrors))) (pow (- 1.0 flat_on) 5.0))))
			mist (mist-at gone))
		(when smooth
			;never seen from behind, as an edge of it may be
			(defq behind (+ (dot way s) 0.02))
			(if (> behind 0.0) (setq s (normalize (- s (* way behind 1.02))))))
		(cond
			((/= (logand finish +vox_finish_clear) 0)
				;glass: a glimpse of what it mirrors, more of that the flatter it
				;is looked along, the sun in it, and on through it, tinted
				(defq back (+ 0.04 (* 0.96 (pow (- 1.0 (max 0.02 (clamp (- (dot way s)) 0.0 1.0))) 5.0))) glance (reflect way s) at (+ p (* s off)))
				(if (and (> (* back (max (:x left) (max (:y left) (:z left)))) 0.03) (/= look +vox_look_plain))
					(setq seen (+ seen (* left back (glimpse at glance (as-far at glance (min (float +vox_side) (- far gone))) gone)))))
				(setq seen (+ seen (* left light 0.8 (pow (max (dot glance sun) 0.0) 700.0)))
					left (* left pane_clear (- 1.0 back) tone))
				(defq over (/ (* (+ pane_thick 0.5) (through-one s)) (max 0.12 (- (dot way s)))))
				(setq from (+ p (* on over)) gone (+ gone over)))
			(:t
				;what is laid on it, by where it is in it if it moves, and which way that faces
				(defq thing_at (nest-thing (int (+ (max thing 0.0) 0.5))) thing_turn (if moves (nest-four (+ thing_at +nest_thing_turn_w)) (vec4 1.0 0.0 0.0 0.0)) lay (if moves (nest-in (home-by p thing_at) thing_at) (+ (- p v) q)))
				(if moves (setq s (quatw-back thing_turn s)))
				;no two voxels quite alike, but for mirrors, those of what moves its own
				(defq grain (fract (* (sin (dot (if moves (+ (floor (- lay (* s 0.25))) (* thing 7.0)) q) (vec3 12.9898 78.233 37.719))) 43758.5453)))
				(when (/= (logand finish (logior +vox_finish_panels +vox_finish_clad)) 0)
					(defq in_panel (panelled lay s gone (if (/= (logand finish +vox_finish_clad) 0) clad_big panel_big)))
					(setq s (:xyz in_panel) tone (* tone (:w in_panel))))
				(when (/= (logand finish +vox_finish_grained) 0)
					(defq in_road (grained lay s))
					(setq s (:xyz in_road) tone (* tone (:w in_road))))
				;wood is of both
				(defq stony (/= (logand finish +vox_finish_veined) 0) in_courses (/= (logand finish (logior +vox_finish_bricks +vox_finish_slabs)) 0))
				(cond
					((and stony in_courses) (setq tone (wooded lay s tone finish)))
					(stony (setq tone (veined lay s tone)))
					(in_courses (setq tone (walled lay s tone finish))))
				;no two stones of a wall are quite alike
				(if (and moves (>= of +vox_mat_loose_first) (<= of +vox_mat_loose_last)) (setq tone (* tone (+ 0.78 (* 0.4 (lattice3 (vec3 thing 2.0 9.0)))))))
				(when (and moves (>= of +vox_mat_domino_first) (<= of +vox_mat_domino_last) (> (abs (:x s)) 0.9))
					(defq dots (pips lay thing))
					(setq s (normalize (+ s (vec3 0.0 (:x dots) (:y dots)))) tone (mix tone pip_tone (:z dots))))
				(if moves (setq s (quatw-turn thing_turn s)))
				(defq lit (lit-at p n s v q off face (if smooth (open-over p s) -1.0) split) tint (mix (vec3 1.0) tone metal)
					out (* tone (mix (+ 0.94 (* 0.12 grain)) 1.0 metal) (- 1.0 shine) (:xyz lit)))
				;the sun itself in it, smaller and brighter the glossier it is
				(if (> gloss 0.5)
					(setq out (+ out (* light tint (:w lit) (* gloss gloss 0.006) (pow (max (dot (reflect way s) sun) 0.0) (pow 2.0 (+ 1.5 (* 0.5 gloss))))))))
				(if (/= look +vox_look_plain)
					(progn
						(defq at (+ (- p v) q (* s off)) glance (reflect way s) matt (* tone (- 1.0 shine)))
						(setq out (+ out (lamps-at at s glance matt tint gloss) (beam-on p at s glance matt tint gloss)))))
				;what glows is seen by its own light, and what glows most is white hot
				;where it is seen straight on
				(setq out (+ out (* (mix tone (vec3 1.0) (* (ease 0.7 1.0 glow) (pow flat_on 2.0))) glow 1.3)))
				(if (> mist 0.001) (setq out (mix out (beyond way) mist)))
				(setq seen (+ seen (* left out)) left (* left shine (- 1.0 mist) (mix (vec3 1.0) tone (* 0.5 metal))))
				(setq way (reflect way s) from (+ p (* s off)))
				;what is left is too little to look for, the air there will do
				(setq mirrored (+ mirrored 1))
				(defq still (max (:x left) (max (:y left) (:z left))))
				(if (or (>= mirrored bounces) (< still faint)) (break))
				(when (or (= mirrored (- bounces 1)) (< still dim))
					(setq seen (+ seen (* left (glimpse from way (as-far from way (- far gone)) gone))) left (vec3 0.0))
					(break)))))
	(if (= look +vox_look_steps)
		(return (vec4 (min (* (vec3 1.0 0.5 0.2) (/ steps 48.0)) (vec3 1.0)) 1.0)))
	;the last mirror of many has what is beyond in it
	(if (> (max (:x left) (max (:y left) (:z left))) 0.0) (setq seen (+ seen (* left (beyond way)))))
	(vec4 (min seen (vec3 1.0)) 1.0))
