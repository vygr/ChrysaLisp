(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/vector.inc")
(import "lib/math/view.inc")
(import "lib/math/quaternion.inc")
(import "lib/nav/helm.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/app_view.inc")
(import "lib/gui/escape.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/planet.inc")
(import "lib/gpu/day.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "apps/media/jukebox/music.inc")
(import "./asked.inc")
(import "./clock.inc")

;A world of voxels, a bit each, 1024 of them each way, joined to itself at
;every face but those it ends at, +vox_ends, where it may be left and looked
;at from out of it, as all of any may, (box-set): by the rest fly on and you
;are back where you were, and in air, at the first lens or a nearer the air is thick before the same
;thing could be seen twice.
;There is no mesh and no triangle but the two the picture is on: the GPU
;goes through the bits themselves, a ray to a pixel, ./march.shader, and
;another from what that meets to the sun, ./lit.shader. The bits are in
;a tree, carved and packed by the GPU, ./grid.inc, from a field,
;./field.shader, solid where that is below 0.

(enums +event +event_size
	(enum prev music next)
	(enum run scene look fly lamp box day))

;the keys the worlds are on, 1 the first of them and 0 the last, and a world's
;number on show is its key
(defq +scene_keys 10)

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip music music_song music_tick carve_task carve_reply try_task try_reply timer))

;what is said of where a world is entered, *entries*
(enums +entry 0
	(enum place facing sky ends voxel))

;who flies: it finds its own way, or the keys do
(enums +fly 0
	(enum auto hand))

;the sizes of the view, max a size up, min a size down
(defq +sizes ''((640 480) (1024 768) (1280 960)) +small ''(640 480)
	;how many times what this task took over a frame till the next
	+pace 4
	;how high the frame is at a distance of 1, at each step of the wheel,
	;the first of them, and how quickly it comes to one; and how far is
	;seen, all of it air by then: a thing and the same thing round the cube
	;are a cube apart, so both are in the one view, half a cube to either
	;side of its middle, from 920 voxels or so on at the first lens, and
	;nearer at a wider, where it is seen
	*lenses* (map (const n2d) '(1.0 0.84 0.7 0.6 0.5 0.42 0.35 0.29 0.24 0.2 0.17 0.14 0.12 0.1 0.084 0.07 0.06)) +lens_first 4 +lens_ease +double_8
	+far (n2d +vox_far) +side (n2d +vox_side)
	;how fast it flies, voxels a second, at each step of - and =, and how
	;soon it gets up to that and eases off, a second; how fast at most it
	;turns to the pointer and rolls, radians a second, how much of the
	;picture's middle does neither, and how long it takes to come to a turn
	*speeds* (map (# (n2d (* %0 +vox_fine))) '(6 12 24 48 96 192)) +speed_first 3 +speed_change +double_1 +speed_ease (n2d 0.6)
	;the keys that fly it, and so take it over
	*fly_keys* (list +sc_w +sc_s +sc_a +sc_d +sc_q +sc_e +sc_left +sc_right)
	+turn_most (n2d 1.2) +roll_most (n2d 1.8) +stick_dead (n2d 0.08) +turn_ease (n2d 0.15)
	;finding its own way: how far it looks ahead, a step at a time, the
	;ways it may turn, and how fast it does
	+ahead (* 96 +vox_fine) +ahead_step (* 6 +vox_fine) +turn_auto (n2d 0.7) +side_look (n2d 0.7) +auto_ease (n2d 0.6) +level_most (n2d 0.7)
	+wander (n2d 0.12)
	;how near a voxel it may come
	+clear +double_5
	;the craft's own lamp: its light at night, how much of that it has by
	;day, when all of it would be too much, how far to the right of the eye it
	;hangs, as one at the eye has every shadow of its own hidden behind what
	;casts it, how many steps out to it are looked at for a wall, and how many
	;times the one that has it is halved, and how soon it is put out to where there is room, a second
	*lamp_light* (map (const n2d) '(1.25 1.15 1.0)) +lamp_day (n2d 0.3) +lamp_right +double_10 +lamp_steps 10 +lamp_halves 6 +lamp_ease +double_4
	;out of a world: how far out of it the eye may go, of one in space or cut
	;out and of one in the air, voxels; how far from its middle it goes round it by
	;itself, and how quickly it comes to that far; how high it is first looked
	;at from, and how far round from the sun
	+out_space (n2d (* 2 +vox_side)) +out_air (n2d (/ +vox_side 4)) +orbit (n2d (/ (* 27 +vox_side) 20)) +orbit_high (n2d 0.45) +orbit_round (n2d 0.7)
	+orbit_ease (n2d (/ +vox_side 4)) +home_turn +double_3
	;how far ahead a ball is thrown from, how fast, and how much of that is up
	+fire_ahead +double_10 +fire_fast (n2d 360) +fire_up (n2d 20)
	files (list "lib/gpu/shaders/sky_vertex.shader" (cat *app_root* "lit.shader")) +mesh_view 1
	;how far a ray goes in space, or to one cut out, all the way to the cube and across it; the planet
	;there, a place of a name, its middle from the world's in its radii, its
	;pole, how fast it turns and its weather goes by, times a day; the sun's
	;light, and what little there is from all about
	+far_out (n2d (* 6 +vox_side)) +planet_name "Voxel" *planet_at* (apply (const doubles) (map (const n2d) '(0.95 0.12 1.45)))
	*planet_pole* (apply (const doubles) (map (const n2d) '(0.3 0.92 -0.25))) +planet_turns +double_1/10 +planet_weather +double_4
	*space_light* (apply (const doubles) (map (const n2d) '(1.15 1.1 1.0))) *space_level* (apply (const doubles) (map (const n2d) '(0.16 0.2 0.28))) *space_above* (apply (const doubles) (map (const n2d) '(0.1 0.12 0.17)))
	;the panels of a hull, Fleet's sheet of them
	+panels_bump "apps/demos/fleet/data/hull_bump.cpm"
	;the veins of polished stone, ./bake_sheets.lisp
	+marble_veins "apps/demos/voxel/data/marble.cpm"
	;bricks and slabs, ./bake_sheets.lisp
	+wall_sheet "apps/demos/voxel/data/walls.cpm"
	;the grain of a road, ./bake_sheets.lisp
	+road_grain "apps/demos/voxel/data/road.cpm" +wood_grain "apps/demos/voxel/data/wood.cpm"
	;the ways a world may end, x, up and z
	*ends_ways* (list +vox_ends_x +vox_ends_y +vox_ends_z)
	;where each world is entered, in steps of +vox_fine voxels, the way that
	;is faced there, what is about it, a +vox_sky, and which ways it
	;ends, the bits of +vox_ends, and how big a voxel is x, up and z, to one
	;another, a +entry each
	*entries* (list
		(list '(256 240 256) '(0.6 -0.2 0.8) +vox_sky_air 0 '(1 1 1))
		(list '(412 176 44) '(-0.66 -0.06 0.9) +vox_sky_air +vox_ends_all '(1 1 1))
		(list '(288 170 288) '(0.4 -0.2 0.9) +vox_sky_air +vox_ends_y '(1 1 1))
		(list '(316 88 496) '(-0.24 -0.05 -1) +vox_sky_air +vox_ends_all '(1 1 1))
		(list '(256 256 256) '(0.6 -0.1 0.8) +vox_sky_air 0 '(1 1 1))
		(list '(200 30 230) '(-0.7 0.05 -0.7) +vox_sky_air +vox_ends_y '(1 1 1))
		(list '(256 288 226) '(0.42 0.12 0.9) +vox_sky_space +vox_ends_all '(1 1 1))
		(list '(256 64 424) '(0 0.08 -1) +vox_sky_air +vox_ends_y '(1 1 1))
		(list '(272 112 358) '(-0.12 -0.3 -1) +vox_sky_air +vox_ends_all '(1 1 1))
		(list '(96 214 40) '(0.55 -0.32 0.72) +vox_sky_air +vox_ends_y '(1 1 1))))

(defq
	;the day, (day-on)
	sun (doubles (const (n2d 0.55)) (const (n2d 0.42)) (const (n2d -0.72))) sun_at sun moon_way sun
	haze (doubles (const (n2d 0.74)) (const (n2d 0.80)) (const (n2d 0.86))) above haze
	daylight (doubles +double_1 +double_1 +double_1) shine daylight night +double_0 day :nil
	;where the eye is, how it is turned, how it spins and how fast it goes
	;its own ways, lib/nav/helm.inc, and the pointer over the picture
	eye (doubles +double_0 +double_0 +double_0) turn (quat-unity)
	spin (doubles +double_0 +double_0 +double_0) vel (doubles +double_0 +double_0 +double_0) stick :nil pressed 0
	fly +fly_auto speed +speed_first
	;how big a voxel of the world is each way, the least of it 1, how many
	;there are to 1, and the most of how big, (size-set). A place is in
	;voxels, all else, a way, a speed, how far, is true
	voxel_size (doubles +double_1 +double_1 +double_1) to_voxels voxel_size voxel_most +double_1
	;is the world a cube cut out of itself, hung in the sky it has
	boxed :nil
	;the craft's own lamp, is it on, and how much of the way out it hangs
	lamp_on :t lamp_out +double_0
	;the step of the lens, and the lens, on its way to it
	lens_step +lens_first lens (elem-get *lenses* +lens_first)
	;the world, and the one wanted, carved between frames
	;the child that carves them, ./child.lisp, the one it is at, one that
	;has come and is to be put on and which that is, how many have, and when it was last asked
	;and those that try its kernels, how many are left
	jobs :nil tries :nil tries_left 0 carving :nil world_next :nil scene_next :nil worlds_come 0 carve_asked 0
	world :nil tumble (Tumble (cat *works_shapes* *castle_shapes* *clock_shapes*)) works :nil colours :nil blanks (list) sheets :nil scene :nil scene_lost :nil scene_want +vox_scene_isles look +vox_look_all
	;the pictures of space, the stars' and the planet's three, once they are
	;wanted, and what the frame's shader is told of the planet's look
	space_maps :nil space_look '()
	select :nil id :t render :nil ladder :nil sub_frames 1
	given 0 frame_took 0 due 0 frames 0 since (pii-time) began (pii-time) frame_last (pii-time)
	want +small size +small shown :nil zoom 0 held (list)
	+rate_least 28 +rate_most 50
	music :nil music_on :t
	;does it all go on, or is it held still
	running :t
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "voxel.tre"))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Voxel" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-spinner *scene* (:value 1 :minimum 0 :maximum (dec +scene_keys))) :connect +event_scene)
		(ui-tool-bar *run* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_run))
		(. (ui-radio-bar *look* (+sym_layers +sym_filled_circle +sym_circle +sym_plain +sym_step)) :connect +event_look)
		(. (ui-radio-bar *fly* (+sym_full_auto +sym_manual) (:paper :paper_toolbar2)) :connect +event_fly)
		(. (ui-toggle-bar *lamp* (+sym_media_live)) :connect +event_lamp)
		(. (ui-toggle-bar *box* (+sym_axis) (:paper :paper_toolbar2)) :connect +event_box)
		(ui-grid *music* (:grid_height 1 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (app-canvas +small))))

(ui-tool-tips *look* '("everything" "no shadows" "no occlusion" "plain" "steps"))
(ui-tool-tips *fly* '("auto" "keys, mouse"))
(ui-tool-tips *lamp* '("lamp, L"))
(ui-tool-tips *box* '("outside, O"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun eye-ways ()
	; (eye-ways) -> (forward right up)
	(bind '(right up back) (quat-axes turn))
	(list (nums-scale back +double_-1) right up))

(defun voxel-of (x)
	; (voxel-of x) -> num
	;the voxel a number is in, the whole one below it
	(defq i (n2i x))
	(if (> (n2d i) x) (dec i) i))

(defun size-set (sides)
	; (size-set (x y z))
	;how big a voxel is each way, to one another
	(defq sides (map (const n2d) sides) least (reduce (const min) sides) most (reduce (const max) sides))
	(setq voxel_size (nums-scale (apply (const doubles) sides) (/ +double_1 least))
		to_voxels (nums-div (const (doubles +double_1 +double_1 +double_1)) voxel_size) voxel_most (/ most least)))

(defun in-space? ()
	; (in-space?) -> :t | :nil
	;is it space that is about the world, and not air
	(and scene (= (elem-get (elem-get *entries* scene) +entry_sky) +vox_sky_space)))

(defun world-ends ()
	; (world-ends) -> bits
	;which ways the world ends, the bits of +vox_ends
	(cond (boxed +vox_ends_all) (scene (elem-get (elem-get *entries* scene) +entry_ends)) (0)))

(defun out-by (at)
	; (out-by at) -> double
	;how far out of the world a place is, truly, by the walls it ends at, 0 in it
	(defq ends (world-ends))
	(reduce (const max) (map (# (if (bits? ends %0) (* %2 (max (neg %1) (- %1 +side))) +double_0)) *ends_ways* at voxel_size) +double_0))

(defun solid-at? (at)
	; (solid-at? at) -> :t | :nil
	;is there a voxel at a place, anywhere, as the cube goes round, or is
	;it further out of a world that does not than the eye may go
	(if (> (defq off (out-by at)) +double_0)
		(> off (if (or boxed (in-space?)) (* +out_space voxel_most) +out_air))
		(apply (const vox-solid?) (cat (list world) (map (const voxel-of) at)))))

(defun open-to (way)
	; (open-to way) -> num
	;how many voxels a way is open for from the eye, +ahead at most, in the
	;world
	(defq step (nums-scale (nums-mul way to_voxels) (n2d +ahead_step)) at eye far 0)
	(while (and (< far +ahead) (= (out-by (setq at (nums-add at step))) +double_0) (not (solid-at? at)))
		(setq far (+ far +ahead_step)))
	far)

(defun eye-go (by)
	; (eye-go by) -> doubles
	;the eye on by so many voxels, each way it can: one that has a voxel too near
	;it is not gone, so it slides along a wall. 1 for each way it went, 0
	;for one it could not
	(defq went (doubles +double_1 +double_1 +double_1))
	(each (lambda (d)
			(defq along (# (elem-set (doubles +double_0 +double_0 +double_0) (!) %0))
				near (nums-add eye (along (+ d (if (< d +double_0) (neg +clear) +clear)))))
			(if (and (/= d +double_0) (solid-at? near) (not (solid-at? eye)))
				(elem-set went (!) +double_0)
				(setq eye (nums-add eye (along d)))))
		by)
	;back into the cube, the ways it goes round
	(defq ends (world-ends))
	(setq eye (apply (const doubles) (map (# (if (bits? ends %1) %0 (- %0 (* +side (n2d (voxel-of (/ %0 +side))))))) eye *ends_ways*)))
	went)

(defun fly-set (by)
	; (fly-set by)
	(setq fly by)
	(. *fly* :set_selected by))

(defun lamp-set (on)
	; (lamp-set on)
	;the craft's own lamp on, or off
	(setq lamp_on on)
	(. *lamp* :set_states (list on)))

(defun lamp-light ()
	; (lamp-light) -> doubles
	;the light of it, more as the night comes on, none if it is off
	(nums-scale (apply (const doubles) *lamp_light*)
		(if lamp_on (+ +lamp_day (* night (- +double_1 +lamp_day))) +double_0)))

(defun lamp-room (way)
	; (lamp-room way) -> double
	;how much of a way out from the eye is clear, 0 to 1, for the lamp: by
	;steps, then where in the one that is not by halves, so that it slides
	;along a wall as the eye turns, as its shadows jump if it does, and a
	;step short of that
	(defq clear? (# (not (solid-at? (nums-add eye (nums-scale way %0))))) step (const (recip (n2d +lamp_steps))) room +double_0)
	(while (and (< room +double_1) (clear? (+ room step))) (setq room (+ room step)))
	(when (< room +double_1)
		(times +lamp_halves
			(setq step (* step +double_1/2))
			(if (clear? (+ room step)) (setq room (+ room step))))
		(setq room (- room (const (recip (n2d +lamp_steps))))))
	(max +double_0 (min room +double_1)))

(defun lamp-hang (dt)
	; (lamp-hang dt) -> doubles
	;where the lamp hangs: in at once for a wall, and out again gently. It is
	;at the eye's side, where tilting the eye does not move it
	(bind '(forward right up) (eye-ways))
	(defq way (nums-mul (nums-scale right +lamp_right) to_voxels) room (lamp-room way))
	(setq lamp_out (min room (+ lamp_out (* dt +lamp_ease))))
	(nums-add eye (nums-scale way lamp_out)))

(defun box-set (on)
	; (box-set on)
	;the world cut out as a cube, or not, its button told
	(setq boxed on)
	(. *box* :set_states (list on)))

(defun home-asked ()
	; (home-asked) -> (spin vel)
	;what it asks of the helm from out of the world: to face its middle, by
	;the ways it ends, and to go into it, or round it if it is cut out
	(bind '(forward right up) (eye-ways))
	(defq ends (world-ends) most (elem-get *speeds* speed)
		home (apply (const doubles) (map (# (if (bits? ends %0) (- (const (/ +side +double_2)) %1) +double_0)) *ends_ways* eye)) home (nums-mul home voxel_size)
		off (vec-length home) to (nums-scale home (/ +double_1 off)) behind (< (nums-dot to forward) +double_0)
		;all it turns if that is behind it, else less the nearer it is to it
		hard (lambda (x) (max +double_-1 (min +double_1 (if behind (if (< x +double_0) +double_-1 +double_1) (* x +home_turn))))))
	(list (doubles (* (hard (nums-dot to up)) +turn_auto) (* (neg (hard (nums-dot to right))) +turn_auto) (* (neg (second right)) +level_most))
		(if boxed
			(doubles most +double_0 (* most (max +double_-1 (min +double_1 (/ (- off (* +orbit voxel_most)) +orbit_ease)))))
			(doubles +double_0 +double_0 most))))

(defun auto-asked ()
	; (auto-asked) -> (spin vel)
	;what its own way asks of the helm: on ahead while that is open,
	;wandering a little, else turned to the side and up or down to what is
	;open furthest; level again, by itself, and the right way up
	(bind '(forward right up) (eye-ways))
	(defq look_to (lambda (way k) (open-to (vec-norm (nums-add forward (nums-scale way k)))))
		on (open-to forward) across (* +wander (sin (/ (n2d (- (pii-time) began)) (const (* +double_5 +double_second)))))
		rise (neg (second forward)))
	(when (< on +ahead)
		(defq east (look_to right +side_look) west (look_to right (neg +side_look))
			top (look_to up +side_look) foot (look_to up (neg +side_look))
			hard (- +double_1 (/ (n2d on) (const (n2d (* 2 +ahead))))))
		(setq across (cond ((>= east (max west on)) hard) ((>= west on) (neg hard)) (across))
			rise (cond ((> top (max foot on)) hard) ((> foot on) (neg hard)) (rise))))
	(list (doubles (* rise +turn_auto) (* (neg across) +turn_auto) (* (neg (second right)) +level_most))
		(doubles +double_0 +double_0 (elem-get *speeds* speed))))

(defun held-way (more less most)
	; (held-way more less most) -> double
	;which way the keys held ask for, most, that back, or 0 for none or both
	(- (if (app-held? more) most +double_0) (if (app-held? less) most +double_0)))

(defun hand-asked ()
	; (hand-asked) -> (spin vel)
	;what the pointer and the keys ask of the helm, as Fleet's: the pointer
	;turns it, less the nearer the lens, left and right roll it, W and S
	;thrust it on and back, A and D to the sides, E and Q up and down
	(defq most (elem-get *speeds* speed) k (* +turn_most (/ lens (elem-get *lenses* +lens_first))))
	(bind '(sx sy) (ifn stick (list +double_0 +double_0)))
	(list (doubles (* k (helm-stick sy +stick_dead)) (* (neg k) (helm-stick sx +stick_dead)) (held-way +sc_left +sc_right +roll_most))
		(doubles (held-way +sc_d +sc_a most) (held-way +sc_e +sc_q most) (held-way +sc_w +sc_s most))))

(defun fly-on (dt)
	; (fly-on dt)
	;the eye turned and gone on by dt, by itself or by hand, the ways it
	;could not go for a wall gone from its speed
	(defq auto (= fly +fly_auto) most (elem-get *speeds* speed))
	(bind '(asked thrust) (cond ((not auto) (hand-asked)) ((> (out-by eye) +double_0) (home-asked)) ((auto-asked))))
	(bind '(to round) (helm-turn turn spin asked (if auto +auto_ease +turn_ease) dt))
	(setq turn to spin round vel (helm-vel vel thrust (* most +speed_change dt) (* most +speed_ease dt)))
	(defq way (helm-way turn vel) went (eye-go (nums-mul (nums-scale way dt) to_voxels)))
	(when (some (# (= %0 +double_0)) went)
		(bind '(forward right up) (eye-ways))
		(setq way (nums-mul way went) vel (doubles (nums-dot way right) (nums-dot way up) (nums-dot way forward)))))

(defun step-by (steps at by)
	; (step-by steps at by) -> num
	;so many steps on from one, or back, none past the ends
	(max 0 (min (dec (length steps)) (+ at by))))

(defun scene-ask (which)
	; (scene-ask which)
	;another world wanted, carved before the next frame, the spinner told
	(setq scene_want (max 0 (min (dec +vox_scene_size) which)))
	(def *scene* :value (% (inc scene_want) +scene_keys))
	(.-> *scene* :layout :dirty_all))

(defun space-made ()
	; (space-made)
	;the stars and the planet, once
	(unless space_maps
		(defq planet (planet-row +planet_earth) maps (planet-maps +planet_name planet) stars (shader-picture "lib/gpu/data/space_sky.cpm"))
		(setq space_maps (cat (list stars) (slice maps +planet_maps_colour (inc +planet_maps_cloud)))
			space_look (cat (list (list 'sky_pixels (apply (const doubles) (map (const n2d) (. stars :pref_size)))))
				(planet-look-vals planet maps)))))

(defun space-vals ()
	; (space-vals) -> ((name val) ...)
	;what the frame's shader is told of space: the sun as the time has it,
	;though it is night for a world in the air, and the planet, turned as
	;far as the time has turned it
	(defq pole (vec-norm *planet_pole*) at (/ (. day :at) +day_total) clock (* at +planet_weather)
		base (vec-norm (vec-cross-3d pole *planet_at*)))
	(cat (list (list 'about +vox_sky_space) (list 'sun sun_at) (list 'light *space_light*)
			(list 'haze *space_level*) (list 'above *space_above*)
			(list 'planet *planet_at*) (list 'pole pole) (list 'meridian (quat-vec3-rot (quat-axis-angle pole (* +double_2pi +planet_turns at)) base))
			(list 'cloud_clock (- clock (floor clock))) (list 'far (* +far_out voxel_most)))
		space_look))

(defun air-vals ()
	; (air-vals) -> ((name val) ...)
	;what it is told of the air, by the time of day, clear all the way to a
	;world cut out
	(list (list 'about +vox_sky_air) (list 'sun sun) (list 'light daylight) (list 'haze haze) (list 'above above) (list 'far (if boxed (* +far_out voxel_most) +far))))

(defun world-enter ()
	; (world-enter)
	;the eye where the world is entered, up from there till it is in the
	;open; or of one cut out, where it is first looked at from
	(bind '(place facing &ignore) (elem-get *entries* scene))
	(bind '(x h z fx fy fz) (map (const n2d) (cat place facing)))
	(defq middle (nums-scale (const (doubles +double_1 +double_1 +double_1)) (const (/ +side +double_2))) up (const (doubles +double_0 +double_1 +double_0)))
	(setq spin (doubles +double_0 +double_0 +double_0) vel (doubles +double_0 +double_0 +double_0))
	(cond
		(boxed
			;to the side of where its light is, the sun or by night in the air the moon
			(defq lit_by (if (in-space?) sun_at sun) to_sun (vec-norm (doubles (first lit_by) +double_0 (third lit_by)))
				from (nums-add (nums-add to_sun (nums-scale (vec-cross-3d up to_sun) +orbit_round)) (nums-scale up +orbit_high)))
			(setq from (vec-norm from) eye (nums-add middle (nums-mul (nums-scale from (* +orbit voxel_most)) to_voxels)) turn (quat-frame (nums-scale from +double_-1) up)))
		(:t (setq eye (nums-scale (doubles x h z) (const (n2d +vox_fine))) turn (quat-frame (vec-norm (doubles fx fy fz)) up))
			(while (some (# (solid-at? (nums-add eye (doubles +double_0 (n2d %0) +double_0)))) '(-6 0 6))
				(elem-set eye 1 (+ (second eye) +double_4))))))

(defun box-turn (on)
	; (box-turn on)
	;the world cut out and looked at from out of it, or gone back into
	(box-set on)
	(if on (fly-set +fly_auto))
	;before the first has come there is none to go out of, and an eye at none is
	;put where it is entered, (scene-enter)
	(if scene (world-enter) (setq eye (doubles +double_0 +double_0 +double_0))))

(defun carve-want ()
	; (carve-want)
	;the world wanted asked for, if it is not the one here nor being made, or
	;that is lost;
	;and with none to ask for the child asked to stay, now and then
	(defq now (pii-time))
	(cond
		(carving)
		((or scene_lost (nor (eql scene scene_want) (and world_next (eql scene_next scene_want))))
			(setq scene_lost :nil carving scene_want carve_asked now)
			(. jobs :add (list (carve-ask +carve_want_world scene_want))))
		((> (- now carve_asked) +carve_stay)
			(setq carve_asked now)
			(. jobs :add (list (carve-ask +carve_want_stay scene_want))))))

(defun carve-come (msg)
	; (carve-come msg)
	;a world the child has made, put on once nothing reads the last,
	;(next-frame), or let go of if another is wanted by now
	(defq which (getf msg +carve_told_num))
	(cond
		((= (getf msg +carve_told_want) +carve_want_world)
			(setq carving :nil)
			(when (= (setq scene_next which) scene_want)
				(unless (setq world_next (carve-world msg (++ worlds_come)))
					(throw "Voxel, no GPU here can carve it !" which))))
		;a new child, the last gone as nothing was asked of it for a while, the
		;machine asleep say: what draws can not find it by its keys any more
		((and (= which +vox_scene_size) (not carving) (not world_next)) (setq scene_lost :t))))

(defun scene-enter ()
	; (scene-enter)
	;the world that has come, and the eye where it is entered, but where it was if
	;that is in the open and it is come back to, or it is out of one cut out,
	;of voxels as big as those of the last
	(defq was scene was_size voxel_size)
	(setq world world_next world_next :nil scene scene_next)
	(size-set (elem-get (elem-get *entries* scene) +entry_voxel))
	(. tumble :world world (map (# (not (bits? (elem-get (elem-get *entries* scene) +entry_ends) %0))) *ends_ways*) (not (in-space?)))
	(setq works (case scene (+vox_scene_works (Works tumble)) (+vox_scene_castle (Castle tumble)) (+vox_scene_clock (Clock tumble))))
	(if (in-space?) (space-made))
	(if (or (and was (nand boxed (> (out-by eye) +double_0) (every (const =) was_size voxel_size))) (solid-at? eye) (= (first eye) (second eye) (third eye) +double_0)) (world-enter)))

(defun ball-from (way)
	; (ball-from way) -> :nil | place
	;where one thrown that way, in voxels, from the eye is first seen: by the eye, or if the
	;world is cut out, or the eye further out than one is kept, where it comes into
	;the cube, if it does
	(cond
		((and (or boxed (tumble-far? eye)) (some (# (nand (< +double_0 %0) (< %0 +side))) eye))
			(if (defq along (ray-box eye way (const (doubles +double_0 +double_0 +double_0)) (const (doubles +side +side +side)) (* +far_out voxel_most)))
				(nums-add eye (nums-scale way (+ along +double_1)))))
		((nums-add eye (nums-scale way +fire_ahead)))))

(defun ball-fire ()
	; (ball-fire)
	;a ball thrown from the eye to where the pointer is, ahead if that is not
	;over the picture, once there is a world. Of one with no up of its own it
	;falls as the eye has it, down
	(bind '(forward right up) (eye-ways))
	(bind '(sx sy) (ifn stick (list +double_0 +double_0)))
	(bind '(w h) size)
	(defq way (nums-mul (vec-norm (nums-add forward (nums-add (nums-scale right (* sx (view-spread lens w h))) (nums-scale up (* sy lens))))) to_voxels))
	(and scene (defq from (ball-from way))
		(. tumble :fire +works_steel from (nums-add (nums-scale way +fire_fast) (nums-scale up +fire_up))
			(if (= scene +vox_scene_shapes) (nums-scale up +double_-1)))))

(defun draw-frame ()
	; (draw-frame)
	(bind '(dt seconds) (app-frame-clock running))
	(day-on seconds)
	(fly-on dt)
	(if works (. works :step dt))
	(.-> tumble (:step dt) (:send eye boxed))
	;held still there is no time for it to go by, so it is there at once
	(setq lens (+ lens (* (- (elem-get *lenses* lens_step) lens) (if running (min +double_1 (* dt +lens_ease)) +double_1))))
	(bind '(w h) size)
	(bind '(forward right up) (eye-ways))
	(sub-frames-frame render (list (list +mesh_view '()
			(cat (list (list 'eye eye) (list 'forward forward) (list 'right right) (list 'up up)
					(list 'spread (doubles (view-spread lens w h) lens)) (list 'look look)
					(list 'beam_at (lamp-hang dt)) (list 'beam_way forward) (list 'beam (lamp-light)))
				(list (list 'ends (world-ends)) (list 'night night) (list 'voxel_size voxel_size) (list 'to_voxels to_voxels)) (if (in-space?) (space-vals) (air-vals)))
			(cat (list (elem-get world +vox_part_lamps) colours) (if (in-space?) space_maps blanks) sheets (. tumble :reads) (vox-reads world)) files))
		'() sub_frames frames +mesh_view)
	(++ frames))

(defun config-default ()
	(scatter (Emap) :version +config_version :zoom 0 :music :nil :day 60 :gpu_rung +sub_frames_rungs
		:scene +vox_scene_isles :look +vox_look_all :fly +fly_auto :speed +speed_first :lamp :t :box :nil
		;no place yet, so the world is entered where it is
		:eye (doubles +double_0 +double_0 +double_0) :turn (quat-unity) :lens_step +lens_first))

(defun view-back ()
	; (view-back)
	;the eye where it was when last left, turned as it was, its lens and its
	;speed, how the frame is drawn and who flies. What was kept may be of
	;a Voxel with more steps than this
	(setq eye (. *config* :find :eye) turn (. *config* :find :turn)
		lens_step (step-by *lenses* (. *config* :find :lens_step) 0) lens (elem-get *lenses* lens_step)
		look (. *config* :find :look) speed (step-by *speeds* (. *config* :find :speed) 0))
	(. *look* :set_selected look)
	(lamp-set (. *config* :find :lamp))
	(box-set (. *config* :find :box))
	(fly-set (. *config* :find :fly)))

(defun config-save ()
	(scatter *config* :zoom zoom :spot (hold-spot) :music music_on :day (n2i (. day :at)) :gpu_rung (. (. ladder :gpu) :rung)
		:scene scene_want :look look :fly fly :speed speed :lamp lamp_on :box boxed :eye eye :turn turn :lens_step lens_step)
	(config-keep +config_file *config*))

(defun making ()
	; (making) -> (what left)
	(list (if (> tries_left 0) "its kernels" "the world") (+ tries_left (if (eql scene scene_want) 0 1))))

(defun next-frame ()
	; (next-frame)
	;the next frame, if the last is whole, of the world that has come if one
	;has: nothing reads the last then
	(cond
		((. render :busy))
		((progn
				;or another is wanted by now
				(unless (eql scene_next scene_want) (setq world_next :nil))
				(if world_next (scene-enter))
				(or (hold-on? (const making)) (not scene)))
			(setq frame_last (pii-time)))
		(:t (defq start (pii-time))
			(if shown (app-canvas-show))
			(app-canvas-new)
			(draw-frame)
			(setq given start frame_took (- (pii-time) start)))))

(defun no-gpu ()
	; (no-gpu)
	;the window, with only why there is nothing in it, till it is closed
	(hold-open "Voxel" "It needs a GPU, and there is none here" +sizes 0)
	(while (/= (view-event (defq msg (mail-read (task-mbox))) +event_run) +event_close)
		(. *window* :event msg))
	(. *window* :close))

(defun fly-about ()
	; (fly-about)
	(defq service (mail-declare (mail-mbox) "@Voxel" "Voxel 1.0"))
	(setq *config* (config-kept +config_file +config_version (config-default)))
	(hold-open "Voxel" "By Chris and Claude" +sizes (. *config* :find :zoom) (. *config* :find :spot))
	(setq select (task-mboxes +select_size) render (Render-tris *canvas* (first files) (second files)))
	(. render :mesh +mesh_view (sky-verts))
	(hold-ready '())
	;a world in the air has nothing in the places of what space is drawn of
	(while (< (length blanks) (const (- +vox_slot_panels +vox_slot_sky))) (push blanks (vox-shared 1 1)))
	(setq world (vox-world) colours (vox-colours *vox_stuffs*) sheets (map (const shader-picture) (list +panels_bump +marble_veins +wall_sheet +road_grain +wood_grain))
		day (Day *day* (n2d (. *config* :find :day)) +double_1)
		ladder (Details 0 +sub_frames_rungs 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		sub_frames (sub-frames-rung (. (. ladder :gpu) :rung)))
	(scene-ask (. *config* :find :scene))
	(view-back)
	;where the sun is, that a world cut out is looked at by
	(day-on +double_0)
	;one child, off this node if there is another, as building a kernel is one
	;long call
	(setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_carve_task) (elem-get select +select_carve_reply) '(1) :t))
	(carve-want)
	;the kernels tried from the last on, as it goes from the first
	(setq tries (Jobs (cat *app_root* "child.lisp") (elem-get select +select_try_task) (elem-get select +select_try_reply) (list +carve_tries +carve_tries) :t)
		tries_left (length vox_makers))
	(. tries :add (map (lambda (_) (carve-ask +carve_want_kernel (!))) vox_makers))
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(app-music-show)
	(app-run-show *run* running)
	(def *window* :tip_mbox (elem-get select +select_tip))
	(setq due (+ (pii-time) +app_timer_rate))
	(mail-timeout (elem-get select +select_timer) +app_timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx) (if (app-frame-due? frame_took +pace) (next-frame)))
			((. music :mail idx msg))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_carve_task) (. jobs :launched msg))
			((= idx +select_carve_reply) (if (. jobs :answered msg) (carve-come msg)))
			((= idx +select_try_task) (if tries (. tries :launched msg)))
			((= idx +select_try_reply)
				(and tries (defq left (. tries :answered msg)) (= (setq tries_left left) 0)
					(progn (. tries :close) (setq tries :nil))))
			((= idx +select_main)
				(cond
					((= (setq id (view-event msg +event_run)) +event_close) (setq id :nil))
					((app-common id +sizes))
					((= id +event_run) (setq running (not running)) (app-run-show *run* running))
					((= id +event_scene) (setq scene_want (% (+ (get :value *scene*) (dec +scene_keys)) +scene_keys)))
					((= id +event_look) (setq look (. *look* :get_selected)))
					((= id +event_fly) (fly-set (. *fly* :get_selected)))
					((= id +event_lamp) (setq lamp_on (first (. *lamp* :get_states))))
					((= id +event_box) (box-turn (first (. *box* :get_states))))
					((= id +event_day) (. day :drag))
					((app-key? msg)
						(when (defq key (app-key-held msg))
							(cond
								((<= 0 (defq to (- key +sc_1)) (dec +vox_scene_size)) (scene-ask to))
								((= key +sc_l) (lamp-set (not lamp_on)))
								((= key +sc_o) (box-turn (not boxed)))
								((= key +sc_minus) (setq speed (step-by *speeds* speed -1)))
								((= key +sc_equals) (setq speed (step-by *speeds* speed 1)))
								((and (= fly +fly_auto) (find key *fly_keys*)) (fly-set +fly_hand))))
						(. *window* :event msg))
					((app-on-view? msg +ev_type_wheel)
						;none of it for a sweep to the side
						(when (/= (defq turns (getf msg +ev_msg_wheel_y)) 0)
							(setq lens_step (step-by *lenses* lens_step (if (> turns 0) 1 -1)))))
					((app-on-view? msg +ev_type_mouse)
						(setq stick (app-stick msg))
						;the left button a ball, once a press
						(defq buttons (getf msg +ev_msg_mouse_buttons))
						(and (bits? buttons +button_left) (not (bits? pressed +button_left)) (ball-fire))
						(setq pressed buttons)
						(. *window* :event msg))
					((app-on-view? msg +ev_type_exit)
						(setq stick :nil)
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t (defq start (pii-time))
				(carve-want)
				(next-frame)
				(app-frame-tick (- (pii-time) start) +pace ladder (elem-get select +select_timer))
				(when (defq rate (app-frame-rate (hold-up?)))
					(. jobs :refresh +carve_patience)
					(if tries (. tries :refresh +carve_patience))
					(if (. ladder :fit rate) (setq sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))))
					(. *status* :set_text (cat (str rate) " frames a second, " (. render :how) ", "
						(tenths (/ (get :took render) 100)) " ms" (sub-frames-status render sub_frames) (app-music-status)))))))
	(config-save)
	(. music :stop)
	(. jobs :close)
	(if tries (. tries :close))
	(. render :close)
	(setq service :nil)
	(. *window* :close))

(defun main ()
	(if (> (gpu-format) +gpu_code_none) (fly-about) (no-gpu)))
