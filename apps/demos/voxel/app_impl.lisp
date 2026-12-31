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
(import "./stuff.inc")
(import "./scenes.inc")

;A scene is leaves, each a shape there is an equation for, lib/nest/shape.inc,
;and there is no mesh and no triangle but the two the picture is on: a ray to
;a pixel goes through the one tree of boxes all of them are in to the first it
;meets, and others from there to the sun and the lamps, ./lit.shader. What
;stands still of one is ./scenes.inc, and what is loose ./tumble.inc.

(enums +event +event_size
	(enum prev music next)
	(group seen (enum run scene mirrors look smooth fly lamp day)))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip music music_song music_tick timer))

;what of a frame is smoothed: none of it, its edges, or all of it
(enums +smooth 0
	(enum off edges all))

;who flies: it finds its own way, or the keys do
(enums +fly 0
	(enum auto hand))

;the sizes of the view, max a size up, min a size down
(defq +sizes ''((640 480) (1024 768) (1280 960)) +small ''(640 480)
	;how many times what this task took over a frame till the next
	+pace 4
	;how high the frame is at a distance of 1, at each step of the wheel,
	;the first of them, and how quickly it comes to one; and how far is seen,
	;all of it air by then
	*lenses* (map (const n2d) '(1.0 0.84 0.7 0.6 0.5 0.42 0.35 0.29 0.24 0.2 0.17 0.14 0.12 0.1 0.084 0.07 0.06)) +lens_first 4 +lens_ease +double_8
	;how many mirrors are seen each in the one before it, at first
	+mirrors_first 2
	;how unlike two pixels are that have an edge between them, the pass whose edges are
	;smoothed and its picture, and how far round a pixel the first ray more goes, by turns
	+edge_least (n2d 0.06) +edge_pass "whole" +edge_picture "p whole" *edge_turns* (map (const n2d) '(0.15 0.65))
	+far (n2d +vox_far) +far_round (n2d +vox_far_round)
	;how fast it flies, units a second, at each step of - and =, and how
	;soon it gets up to that and eases off, a second; how fast at most it
	;turns to the pointer and rolls, radians a second, how much of the
	;picture's middle does neither, how long it takes to come to a turn, how
	;fast it comes level again by hand, slower than by itself, and how upright
	;it is, the up of its top, at the least for a turn not to lean it at all
	*speeds* (map (const n2d) '(12 24 48 96 192 384)) +speed_first 3 +speed_change +double_1 +speed_ease (n2d 0.6)
	;the keys that fly it, and so take it over
	*fly_keys* (list +sc_w +sc_s +sc_a +sc_d +sc_q +sc_e +sc_left +sc_right)
	+turn_most (n2d 1.2) +roll_most (n2d 1.8) +stick_dead (n2d 0.08) +turn_ease (n2d 0.15) +level_hand (n2d 0.35) +level_over +double_1/2
	;finding its own way: how far it looks ahead, how far to a side that is, and
	;how fast it turns
	+ahead (n2d 192) +turn_auto (n2d 0.7) +side_look (n2d 0.7) +auto_ease (n2d 0.6) +level_most (n2d 0.7)
	+wander (n2d 0.12)
	;how near a thing it may come, and how far out of all there is it may go,
	;and does before it turns back by itself
	+clear +double_5 +out_most (n2d 1000) +out_auto (n2d 120)
	;the craft's own lamp: its light at night, how much of that it has by
	;day, when all of it would be too much, how far to the right of the eye it
	;hangs, as one at the eye has every shadow of its own hidden behind what
	;casts it, how near a wall it does, and how soon it is put out to where there is room, a second
	*lamp_light* (map (const n2d) '(1.25 1.15 1.0)) +lamp_day (n2d 0.3) +lamp_right +double_10 +lamp_clear +double_1 +lamp_ease (n2d 40)
	;how soon it turns to go back
	+home_turn +double_3
	;how far ahead a ball is thrown from, how fast, and how much of that is up
	+fire_ahead +double_10 +fire_fast (n2d 360) +fire_up (n2d 20)
	files (list "lib/gpu/shaders/sky_vertex.shader" (cat *app_root* "lit.shader")) +mesh_view 1 +space_maps 4
	;how far a ray goes in space; the planet there, a place of a name, its middle from the world's in its radii, its
	;pole, how fast it turns and its weather goes by, times a day; the sun's
	;light, and what little there is from all about
	+far_out (n2d 6000) +planet_name "Voxel" *planet_at* (apply (const doubles) (map (const n2d) '(0.95 0.12 1.45)))
	*planet_pole* (apply (const doubles) (map (const n2d) '(0.3 0.92 -0.25))) +planet_turns +double_1/10 +planet_weather +double_4
	*space_light* (apply (const doubles) (map (const n2d) '(1.15 1.1 1.0))) *space_level* (apply (const doubles) (map (const n2d) '(0.16 0.2 0.28))) *space_above* (apply (const doubles) (map (const n2d) '(0.1 0.12 0.17)))
	;the panels of a hull, Fleet's sheet of them
	+panels_bump "apps/demos/fleet/data/hull_bump.cpm"
	;the veins of polished stone, ./bake_sheets.lisp
	+marble_veins "apps/demos/voxel/data/marble.cpm"
	;bricks and slabs, ./bake_sheets.lisp
	+wall_sheet "apps/demos/voxel/data/walls.cpm"
	;the grain of a road, ./bake_sheets.lisp
	+road_grain "apps/demos/voxel/data/road.cpm" +wood_grain "apps/demos/voxel/data/wood.cpm")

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
	;the craft's own lamp, is it on, and how much of the way out it hangs
	lamp_on :t lamp_out +double_0
	;the step of the lens, and the lens, on its way to it
	lens_step +lens_first lens (elem-get *lenses* +lens_first)
	;the scene, the one wanted, what is loose in it, its set of that, and all that is of it
	scene :nil scene_want +vox_scene_castle tumble (Tumble (cat *works_shapes* *castle_shapes* *clock_shapes* *traffic_shapes*)) works :nil world_low :nil world_high :nil world_round :nil
	;its recordings, and how long since any were last played
	sounds :nil heard_for +double_0
	look +vox_look_all smooth +smooth_edges colours :nil blanks (list) sheets :nil
	;the pictures of space, the stars' and the planet's three, once they are
	;wanted, and what the frame's shader is told of the planet's look
	space_maps :nil space_look '()
	select :nil id :t render :nil ladder :nil sub_frames 1
	given 0 frame_took 0 due 0 frames 0 since (pii-time) began (pii-time) frame_last (pii-time)
	want +small size +small shown :nil zoom 0 held (list)
	;it is to keep up with the display: less of it smoothed under the one, more over the other
	+rate_least 50 +rate_most 58
	;how long the ripples of water take to be as they were, in seconds
	+water_turn (n2d 24)
	music :nil music_on :t
	;does it all go on, or is it held still
	running :t
	*config* :nil +config_version 102 +config_file (cat (get :home *env*) "voxel.tre"))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Voxel" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_fillh))
		(ui-label _ (:text "Scene" :font :font_body))
		(. (ui-spinner *scene* (:value 1 :minimum 1 :maximum +vox_scene_size)) :connect +event_scene)
		(ui-label _ (:text "Mirrors" :font :font_body))
		(. (ui-spinner *mirrors* (:value +mirrors_first :minimum 1 :maximum 3)) :connect +event_mirrors)
		(ui-tool-bar *run* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_run))
		(. (ui-radio-bar *look* (+sym_layers +sym_filled_circle +sym_circle +sym_plain)) :connect +event_look)
		(. (ui-radio-bar *smooth* (+sym_rect +sym_group +sym_filled_rect) (:paper :paper_toolbar2)) :connect +event_smooth)
		(. (ui-radio-bar *fly* (+sym_full_auto +sym_manual)) :connect +event_fly)
		(. (ui-toggle-bar *lamp* (+sym_media_live)) :connect +event_lamp)
		(ui-grid *music* (:grid_height 1 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-app-view +small))

(ui-tool-tips *look* '("everything" "no shadows" "no occlusion" "plain"))
(ui-tool-tips *smooth* '("no smoothing" "edges" "all"))
(ui-tool-tips *fly* '("auto" "keys, mouse"))
(ui-tool-tips *lamp* '("lamp, L"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun eye-ways ()
	; (eye-ways) -> (forward right up)
	(bind '(right up back) (quat-axes turn))
	(list (nums-scale back +double_-1) right up))

(defun in-space? ()
	; (in-space?) -> :t | :nil
	;is it space that is about the world, and not air
	(and scene (= (elem-get (elem-get *scenes* scene) +scene_sky) +vox_sky_space)))

(defun out-by (at)
	; (out-by at) -> double
	;how far out of all there is of a scene a place is, 0 in it
	(vec-length (nums-max (nums-max (nums-sub world_low at) (nums-sub at world_high)) (const (doubles +double_0 +double_0 +double_0)))))

(defun solid-at? (at)
	; (solid-at? at) -> :t | :nil
	;is there anything that stands still too near a place, or is it further out
	;of the scene than the eye may go
	(or (> (out-by at) +out_most) (nempty? (. (get :physics tumble) :near at +clear +tumble_wall))))

(defun open-to (way far)
	; (open-to way far) -> double
	;how far a way is open from the eye, that far at most
	(if (defq hit (. (get :physics tumble) :cast eye way far :nil +tumble_wall)) (second hit) far))

(defun eye-go (by)
	; (eye-go by) -> doubles
	;the eye on by so much, each way it can: one that has something too near
	;it is not gone, so it slides along a wall. 1 for each way it went, 0
	;for one it could not
	(defq went (doubles +double_1 +double_1 +double_1) free (not (solid-at? eye)))
	(each (lambda (d)
			(defq near (cat eye))
			(elem-set near (!) (+ (elem-get near (!)) d))
			(if (and free (/= d +double_0) (solid-at? near))
				(elem-set went (!) +double_0)
				(setq eye near)))
		by)
	went)

(defun eye-home (at)
	; (eye-home at) -> doubles
	;a place where it is in the one round there is of a scene that goes round, about 0
	(if world_round (collide-near-of at world_round) at))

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

(defun lamp-hang (dt)
	; (lamp-hang dt) -> doubles
	;where the lamp hangs: in at once for a wall, and out again gently. It is
	;at the eye's side, where tilting the eye does not move it
	(bind '(forward right up) (eye-ways))
	(setq lamp_out (min (max +double_0 (- (open-to right (const (+ +lamp_right +lamp_clear))) +lamp_clear)) (+ lamp_out (* dt +lamp_ease))))
	(nums-add eye (nums-scale right lamp_out)))

(defun level-asked (across most)
	; (level-asked across most) -> double
	;the roll to ask for with a turn to a side, about its own up. Looking up
	;or down such a turn leans it over: first what undoes that, and with it
	;what brings it level, most at the most, less the nearer it is to it, all
	;of it from upside down, and less the more it looks straight up or down,
	;where there is no level
	(bind '(forward right up) (eye-ways))
	(defq lean (second right) over (second up) far (sqrt (+ (* lean lean) (* over over))))
	(- (/ (* (neg across) (second forward) over) (max (* over over) (const (* +level_over +level_over))))
		(* most (cond ((>= over +double_0) lean) ((>= lean +double_0) far) ((neg far))))))

(defun home-asked ()
	; (home-asked) -> (spin vel)
	;what it asks of the helm from out of the scene: to face its middle, and go to it
	(bind '(forward right up) (eye-ways))
	(defq to (vec-norm (nums-sub (nums-scale (nums-add world_low world_high) +double_1/2) eye)) behind (< (nums-dot to forward) +double_0)
		;all it turns if that is behind it, else less the nearer it is to it
		hard (lambda (x) (max +double_-1 (min +double_1 (if behind (if (< x +double_0) +double_-1 +double_1) (* x +home_turn))))))
	(defq across (* (neg (hard (nums-dot to right))) +turn_auto))
	(list (doubles (* (hard (nums-dot to up)) +turn_auto) across (level-asked across +level_most))
		(doubles +double_0 +double_0 (elem-get *speeds* speed))))

(defun auto-asked ()
	; (auto-asked) -> (spin vel)
	;what its own way asks of the helm: on ahead while that is open,
	;wandering a little, else turned to the side and up or down to what is
	;open furthest; level again, by itself, and the right way up
	(bind '(forward right up) (eye-ways))
	(defq look_to (lambda (way k) (open-to (vec-norm (nums-add forward (nums-scale way k))) +ahead))
		on (open-to forward +ahead) across (* +wander (sin (/ (n2d (- (pii-time) began)) (const (* +double_5 +double_second)))))
		rise (neg (second forward)))
	(when (< on +ahead)
		(defq east (look_to right +side_look) west (look_to right (neg +side_look))
			top (look_to up +side_look) foot (look_to up (neg +side_look))
			hard (- +double_1 (/ on (const (* +double_2 +ahead)))))
		(setq across (cond ((>= east (max west on)) hard) ((>= west on) (neg hard)) (across))
			rise (cond ((> top (max foot on)) hard) ((> foot on) (neg hard)) (rise))))
	(setq across (* (neg across) +turn_auto))
	(list (doubles (* rise +turn_auto) across (level-asked across +level_most))
		(doubles +double_0 +double_0 (elem-get *speeds* speed))))

(defun held-way (more less most)
	; (held-way more less most) -> double
	;which way the keys held ask for, most, that back, or 0 for none or both
	(- (if (app-held? more) most +double_0) (if (app-held? less) most +double_0)))

(defun hand-asked ()
	; (hand-asked) -> (spin vel)
	;what the pointer and the keys ask of the helm, as Fleet's: the pointer
	;turns it, less the nearer the lens, left and right roll it, and with
	;neither held it comes slowly level, W and S thrust it on and back, A and
	;D to the sides, E and Q up and down
	(defq most (elem-get *speeds* speed) k (* +turn_most (/ lens (elem-get *lenses* +lens_first))))
	(bind '(sx sy) (ifn stick (list +double_0 +double_0)))
	(defq across (* (neg k) (helm-stick sx +stick_dead)) roll (held-way +sc_left +sc_right +roll_most))
	(list (doubles (* k (helm-stick sy +stick_dead)) across (if (= roll +double_0) (level-asked across +level_hand) roll))
		(doubles (held-way +sc_d +sc_a most) (held-way +sc_e +sc_q most) (held-way +sc_w +sc_s most))))

(defun fly-on (dt)
	; (fly-on dt)
	;the eye turned and gone on by dt, by itself or by hand, the ways it
	;could not go for a wall gone from its speed
	(defq auto (= fly +fly_auto) most (elem-get *speeds* speed))
	(bind '(asked thrust) (cond ((not auto) (hand-asked)) ((> (out-by eye) +out_auto) (home-asked)) ((auto-asked))))
	(bind '(to round) (helm-turn turn spin asked (if auto +auto_ease +turn_ease) dt))
	(setq turn to spin round vel (helm-vel vel thrust (* most +speed_change dt) (* most +speed_ease dt)))
	(defq way (helm-way turn vel) went (eye-go (nums-scale way dt)))
	(setq eye (eye-home eye))
	(when (some (# (= %0 +double_0)) went)
		(bind '(forward right up) (eye-ways))
		(setq way (nums-mul way went) vel (doubles (nums-dot way right) (nums-dot way up) (nums-dot way forward)))))

(defun step-by (steps at by)
	; (step-by steps at by) -> num
	;so many steps on from one, or back, none past the ends
	(max 0 (min (dec (length steps)) (+ at by))))

(defun scene-ask (which)
	; (scene-ask which)
	;another scene wanted, there before the next frame, the spinner told
	(setq scene_want (max 0 (min (dec +vox_scene_size) which)))
	(def *scene* :value (inc scene_want))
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
			(list 'cloud_clock (- clock (floor clock))) (list 'far +far_out))
		space_look))

(defun air-vals ()
	; (air-vals) -> ((name val) ...)
	;what it is told of the air, by the time of day
	(list (list 'about +vox_sky_air) (list 'sun sun) (list 'light daylight) (list 'haze haze) (list 'above above) (list 'far (if world_round +far_round +far))))

(defun scene-enter ()
	; (scene-enter)
	;the scene wanted put in place of the last, and the eye where it is entered, or
	;if it is the first where it was, if that is in the open
	(defq was scene)
	(setq scene scene_want)
	(enum-bind +scene (elem-get *scenes* scene) leaves loose sky round place facing)
	(setq world_round (if round (apply (const scene-at) round)))
	(defq scenery (. tumble :scenery world_round))
	(leaves scenery)
	(bind '(low high) (. scenery :box))
	(setq world_low low world_high high)
	(. tumble :world scenery (= sky +vox_sky_air))
	(setq works (if loose (loose tumble)))
	(if (in-space?) (space-made))
	(when (or was (every (# (= %0 +double_0)) eye) (solid-at? eye))
		(setq eye (apply (const scene-at) place) turn (quat-frame (vec-norm (apply (const scene-at) facing)) (const (doubles +double_0 +double_1 +double_0)))
			spin (doubles +double_0 +double_0 +double_0) vel (doubles +double_0 +double_0 +double_0))))

(defun ball-fire ()
	; (ball-fire)
	;a ball thrown from the eye to where the pointer is, ahead if that is not
	;over the picture, once there is a scene. In one that goes round up and down, with no floor, it
	;falls the way that is down as it is thrown
	(bind '(forward right up) (eye-ways))
	(bind '(sx sy) (ifn stick (list +double_0 +double_0)))
	(bind '(w h) size)
	(defq way (vec-norm (nums-add forward (nums-add (nums-scale right (* sx (view-spread lens w h))) (nums-scale up (* sy lens))))))
	(if scene (. tumble :fire +works_steel (nums-add eye (nums-scale way +fire_ahead)) (nums-add (nums-scale way +fire_fast) (nums-scale up +fire_up))
		(and world_round (> (second world_round) +double_0) (not (in-space?)) (nums-scale up +double_-1)))))

(defun knocks-heard (dt)
	; (knocks-heard dt)
	;what knocked, played every so often, from where it was
	(when (>= (setq heard_for (+ heard_for dt)) +heard_every)
		(setq heard_for +double_0)
		(heard-play sounds (heard-knocks (. tumble :heard) eye (second (eye-ways))))))

(defun draw-frame ()
	; (draw-frame)
	(bind '(dt seconds) (app-frame-clock running))
	(day-on seconds)
	(fly-on dt)
	(if works (. works :step dt))
	(.-> tumble (:step dt) (:send eye))
	(knocks-heard dt)
	;held still there is no time for it to go by, so it is there at once
	(setq lens (+ lens (* (- (elem-get *lenses* lens_step) lens) (if running (min +double_1 (* dt +lens_ease)) +double_1))))
	(bind '(w h) size)
	(bind '(forward right up) (eye-ways))
	;the frame, and once more over a picture of it if its edges are smoothed
	(defq vals (cat (list (list 'eye eye) (list 'forward forward) (list 'right right) (list 'up up)
				(list 'spread (doubles (view-spread lens w h) lens)) (list 'look look) (list 'mirrors_deep (get :value *mirrors*))
				(list 'beam_at (lamp-hang dt)) (list 'beam_way forward) (list 'beam (lamp-light))
				(list 'edge_least +edge_least) (list 'edge_from (elem-get *edge_turns* (% frames (length *edge_turns*))))
				(list 'pixel (doubles (recip (n2d w)) (recip (n2d h)))))
			(list (list 'night night) (list 'water_clock (- (defq turns (/ seconds +water_turn)) (floor turns)))) (if (in-space?) (space-vals) (air-vals)))
		space (if (in-space?) space_maps (slice blanks 0 -2)) reads (cat (list colours) sheets (. tumble :reads))
		drawn (lambda (rays whole) (list (list +mesh_view '() (cat vals (list (list 'edge_rays rays))) (cat space (list whole) reads) files))))
	(if (and (= smooth +smooth_edges) (> sub_frames 1) (. render :gpu?))
		(. render :frame (drawn (dec sub_frames) +edge_picture) (list (list +edge_pass w h (get :cull render) (drawn 0 (last blanks)))))
		(sub-frames-frame render (drawn 0 (last blanks)) '() (if (= smooth +smooth_off) 1 sub_frames) frames +mesh_view))
	(++ frames))

(defun config-default ()
	(scatter (Emap) :version +config_version :zoom 0 :music :nil :day 60 :gpu_rung +sub_frames_rungs
		;by names of their own, as a Voxel before this kept a place in a cube by others
		:stage +vox_scene_castle :look +vox_look_all :smooth +smooth_edges :mirrors +mirrors_first :fly +fly_auto :speed +speed_first :lamp :t
		;no place yet, so the world is entered where it is
		:place (doubles +double_0 +double_0 +double_0) :faced (quat-unity) :lens_step +lens_first))

(defun view-back ()
	; (view-back)
	;the eye where it was when last left, turned as it was, its lens and its
	;speed, how the frame is drawn and who flies. What was kept may be of
	;a Voxel with more steps than this
	(setq eye (. *config* :find :place) turn (. *config* :find :faced)
		lens_step (step-by *lenses* (. *config* :find :lens_step) 0) lens (elem-get *lenses* lens_step)
		look (. *config* :find :look) smooth (. *config* :find :smooth) speed (step-by *speeds* (. *config* :find :speed) 0))
	(. *look* :set_selected look)
	(. *smooth* :set_selected smooth)
	(def *mirrors* :value (. *config* :find :mirrors))
	(.-> *mirrors* :layout :dirty_all)
	(lamp-set (. *config* :find :lamp))
	(fly-set (. *config* :find :fly)))

(defun config-save ()
	(scatter *config* :zoom zoom :spot (hold-spot) :music music_on :day (n2i (. day :at)) :gpu_rung (. (. ladder :gpu) :rung)
		:stage scene_want :look look :smooth smooth :mirrors (get :value *mirrors*) :fly fly :speed speed :lamp lamp_on :place eye :faced turn :lens_step lens_step)
	(config-keep +config_file *config*))

(defun making ()
	; (making) -> (what left)
	;what a first frame waits for but its shaders, nothing: a scene is there at once
	(list "the scene" 0))

(defun next-frame ()
	; (next-frame)
	;the next frame, if the last is whole, of another scene if one is wanted:
	;nothing reads the last then
	(cond
		((. render :busy))
		((progn
				(unless (eql scene scene_want) (scene-enter))
				(hold-on? (const making)))
			(setq frame_last (pii-time)))
		((app-still? running))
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
	(setq select (task-mboxes +select_size) render (Render-tris *canvas* (first files) (second files) :flat))
	(. render :mesh +mesh_view (sky-verts))
	(hold-ready '())
	;a world in the air has nothing in the places of what space is drawn of
	;for each of space, and one for the frame when it is not to be read
	(times (inc +space_maps) (push blanks (vox-shared 1 1)))
	(setq colours (vox-colours *vox_stuffs*) sheets (map (const shader-picture) (list +panels_bump +marble_veins +wall_sheet +road_grain +wood_grain))
		day (Day *day* (n2d (. *config* :find :day)) +double_1)
		ladder (Details 0 +sub_frames_rungs 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		sub_frames (sub-frames-rung (. (. ladder :gpu) :rung)))
	(scene-ask (. *config* :find :stage))
	(view-back)
	(day-on +double_0)
	(setq sounds (Sounds *heard_files*) music (Music select +select_music) music_on (. *config* :find :music))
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
			((= idx +select_main)
				(cond
					((= (setq id (view-event msg +event_run)) +event_close) (setq id :nil))
					((app-common id +sizes))
					((= id +event_run) (setq running (not running)) (app-run-show *run* running))
					((= id +event_scene) (setq scene_want (dec (get :value *scene*))))
					((= id +event_look) (setq look (. *look* :get_selected)))
					((= id +event_smooth) (setq smooth (. *smooth* :get_selected)))
					((= id +event_fly) (fly-set (. *fly* :get_selected)))
					((= id +event_lamp) (setq lamp_on (first (. *lamp* :get_states))))
					((= id +event_day) (. day :drag))
					((app-key? msg)
						(when (defq key (app-key-held msg))
							(app-wake)
							(cond
								((<= 0 (defq to (- key +sc_1)) (dec +vox_scene_size)) (scene-ask to))
								((= key +sc_l) (lamp-set (not lamp_on)))
								((= key +sc_minus) (setq speed (step-by *speeds* speed -1)))
								((= key +sc_equals) (setq speed (step-by *speeds* speed 1)))
								((and (= fly +fly_auto) (find key *fly_keys*)) (fly-set +fly_hand))))
						(. *window* :event msg))
					((app-on-view? msg +ev_type_wheel)
						;none of it for a sweep to the side
						(when (/= (defq turns (getf msg +ev_msg_wheel_y)) 0)
							(setq lens_step (step-by *lenses* lens_step (if (> turns 0) 1 -1)))
							(app-wake)))
					((app-on-view? msg +ev_type_mouse)
						(setq stick (app-stick msg))
						;the left button a ball, once a press
						(defq buttons (getf msg +ev_msg_mouse_buttons))
						(and (bits? buttons +button_left) (not (bits? pressed +button_left)) (app-wake) (ball-fire))
						(setq pressed buttons)
						(. *window* :event msg))
					((app-on-view? msg +ev_type_exit)
						(setq stick :nil)
						(. *window* :event msg))
					((. *window* :event msg)))
				;its tools change what is seen, held or not
				(and id (within id +event_seen) (app-wake)))
			(:t (defq start (pii-time))
				(next-frame)
				(app-frame-tick (- (pii-time) start) +pace ladder (elem-get select +select_timer))
				(defq still (app-still? running))
				(if still (. *status* :set_text (cat "held" (app-music-status))))
				(when (defq rate (app-frame-rate (or still (hold-up?))))
					(if (. ladder :fit rate) (setq sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))))
					(. *status* :set_text (cat (str rate) " frames a second, " (. render :how) ", "
						(tenths (/ (get :took render) 100)) " ms" (sub-frames-status render (if (= smooth +smooth_off) 1 sub_frames)) (app-music-status)))))))
	(config-save)
	(. music :stop)
	(. render :close)
	(. sounds :close)
	(setq service :nil)
	(. *window* :close))

(defun main ()
	(if (> (gpu-format) +gpu_code_none) (fly-about) (no-gpu)))
