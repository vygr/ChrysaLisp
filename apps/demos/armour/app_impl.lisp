(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/detail.inc")
(import "lib/gpu/sub_frames.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/day.inc")
(import "lib/gpu/sun.inc")
(import "lib/math/random.inc")
(import "apps/media/jukebox/music.inc")
(import "service/audio/app.inc")
(import "lib/consts/numbers.inc")
(import "lib/consts/scodes.inc")
(import "./buildings.inc")
(import "./jobs.inc")

;A walking machine in a city made from the name typed, its seed, city.inc:
;its blocks and roads a tile at a time by a farm of children, the nearest
;first, and the badlands round it, under the sky of a day that goes round,
;lib/gpu/day.inc, drawn by a (Render-tris), lib/gpu/render_farm.inc. You
;are in its cockpit: its legs walk where the arrow keys say, or the
;autopilot's, and its body turns from the hip to face where the pointer
;is, slowly, as a heavy machine does. docs/apps/armour.md

(enums +event +event_user
	(enum name walk mode prev music next day))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's sizes, the min and max buttons
(defq +sizes ''((854 480) (1366 768) (1706 960)) +small ''(854 480))

(defq +timer_rate (/ 1000000 60)
	;how many times what this task took over a frame till the next, so it
	;has a quarter of its node at most, half when the GPU draws the frames
	+pace 4 +pace_gpu 2
	;how high the frame is at a distance of 1, and how near and far it sees
	+spread_y +double_1/2 +near +double_1 +far (n2d 9000)
	;the walker: how high its eye, how fast it walks at most, forward and
	;back, how fast it gets up to it and how fast it stops, how fast its
	;legs turn, a second
	+eye_high +double_10 +walk_most (n2d 8) +walk_back +double_3 +walk_up (n2d 2.5) +walk_down +double_5
	+leg_turn (n2d 0.45)
	;its body: how fast it turns at most, a second, and how fast for each of
	;the angle to where it is to face, how far it turns from its legs before
	;they step round to follow, and how far it looks down and up
	+body_turn (n2d 0.9) +body_follow +double_2 +twist_most (n2d 2.09) +look_down (n2d -0.4) +look_up (n2d 0.6)
	;a step: how far, how far the eye dips and sways as it goes, and how
	;hard the view is jolted as a foot comes down
	+stride (n2d 6.5) +dip (n2d 0.22) +sway (n2d 0.12) +jolt (n2d 0.012)
	;a step's sounds, the left foot's and the right's, how far into each the
	;foot comes down, how loud and how far to the side of the foot; how slow a step under way is finished at
	;the least, and how long the jolt of a foot coming down lasts
	+step_files ''("media/sounds/mechs/step_1.wav" "media/sounds/mechs/step_2.wav") +step_lead (n2d 0.44) +step_loud (n2d 0.8) +step_pan 40
	+step_least (n2d 1.5) +jolt_for (n2d 0.15)
	;how near the edge it may go, and how near a junction the autopilot
	;counts as there
	+edge_keep (n2d 10) +auto_there (n2d 6)
	;the day: how many times slower it goes than lib/gpu/day.inc's, and the
	;steps of its slider
	+day_slow +double_2
	+second (n2d 1000000) +thousand (n2d 1000)
	;the meshes by their numbers: the sky, then the city's from +mesh_city,
	;+city_meshes a city, its tiles and its badlands last, the last city's
	;let go of
	+mesh_sky 1 +mesh_city 100 +mesh_built (inc (* +tiles +tiles)) +mesh_kit (inc (* 2 +tiles +tiles))
	+city_meshes (+ (inc (* 2 +tiles +tiles)) (* +blocks +blocks))
	;the blocks round the walker's own whose buildings are drawn as their
	;kits, so many either way, and from how many either way those made are
	;let go
	+kit_near 1 +kit_keep 3
	sky_files (list "lib/gpu/shaders/sky_reversed_vertex.shader" "lib/gpu/shaders/day_sky.shader")
	+ground_vertex (cat *app_root* "ground_vertex.shader") +ground_lit (cat *app_root* "ground_lit.shader")
	+building_vertex (cat *app_root* "building_vertex.shader")
	*built_files* (list +building_vertex (cat *app_root* "building_lit.shader"))
	;the light's two maps, lib/gpu/sun.inc, shade.shader: the wide one, of
	;all the buildings, round the walker, and the near one, much finer, of
	;those near, ahead of it, each so many pixels across, so many metres
	;across and deep along the light, the near one's middle so far of its
	;size ahead; how far out from a face each is looked up, of a pixel;
	;drawn again as the walker goes so far, the light turns, or so long
	;goes, or the kits change; none with the light this low, or by the
	;nodes
	sun_files (list (cat *app_root* "building_sun.shader") "lib/gpu/shaders/sun_depth.shader")
	+sun_texels 4096 +sun_size (n2d 2000) +sun_deep (n2d 3000)
	+near_texels 4096 +near_size (n2d 400) +near_deep (n2d 1200) +near_ahead (n2d 0.3)
	+sun_push (n2d 1.5) +sun_moved (n2d 40) +sun_turned (n2d 0.99996) +sun_every 3000000 +sun_low (n2d 0.08)
	;the views the maps were last drawn with, (wide near), and where from,
	;the light's way, when, and the kits' hole; a picture for a map that is
	;not drawn
	sun_drawn :nil sun_from :nil sun_way :nil sun_time 0 sun_hole :nil sun_blank :nil
	;the city: its name and seed, its plan, the numbers of its meshes, which
	;tiles have come and whether the badlands have; the farm making them
	name "first light" seed 0 plan :nil city_ids :nil had :nil built :nil kits :nil kit_shown :nil bad_had :nil
	;the city's map for the glass, building_lit.shader's city_map, and the
	;phases of its ground's waves
	city_pic :nil waves :nil jobs :nil
	;the walker: where it is, the way its legs face and its body, and how far
	;up it looks, 0 north, a turn to the right more; how fast it walks, how
	;far through its steps; who walks and who aims, :auto the autopilot
	;both, :semi it walks and the pointer aims, :manual the arrow keys walk;
	;the junction the autopilot walks to and the one it came from, (i j)
	;each
	wx +double_0 wz +double_0 legs +double_0 body +double_0 pitch +double_0 speed +double_0 pace_at +double_0
	;the step sounds' handles; the step whose sound has played, and its foot
	;coming down: when, from where in the pace and when it began; when the
	;last came down
	step_sounds :nil step_said 0 fall_at :nil fall_from +double_0 fall_start +double_0 fell_at (const (n2d -1000))
	mode :auto modes '(:auto :semi :manual) auto_to :nil auto_from :nil
	;whether it walks, or is held where it is, its clock stopped too; the
	;keys held; the pointer over the picture
	walking :t held (list) stick :nil
	;the day: where in it it started, where it is, when a hand last had its
	;slider, and what it is, (day-state)
	day_start +double_0 day_at +double_0 day_dragged 0
	sun_at (doubles +double_0 +double_1 +double_0) moon_way (doubles +double_0 +double_1 +double_0)
	sun (doubles +double_0 +double_1 +double_0) haze (doubles +double_1/2 +double_1/2 +double_1/2)
	above (doubles +double_1/2 +double_1/2 +double_1/2) daylight (doubles +double_1 +double_1 +double_1)
	night +double_0
	select :nil id :t render :nil frames 0 since (pii-time) began (pii-time) frame_last (pii-time)
	given 0 frame_took 0 due 0
	want +small size +small shown :nil zoom 0
	sub_frames 1 ladder :nil +rate_least 28 +rate_most 50
	music :nil music_on :t
	*config* :nil +config_version 100 +config_file (cat (get :home *env*) "armour.tre"))

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;only ever shown, every frame of it the render's, so it has no pixmap,
	;+canvas_flag_free; opaque, black till the first
	(bind '(w h) size)
	(.-> (Canvas w h 1 +canvas_flag_free)
		(:set_flags +view_flag_opaque +view_flag_opaque)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Armour" (+sym_close +sym_max +sym_min) +event_close)
	;the city by its name, any name; the walk, held and let go; who walks and
	;aims; the music, the song last, cut off where the row ends; the bars of
	;tools each the other toolbar colour from the last
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		(ui-tool-bar *walk* (:paper :paper_toolbar2)
			(ui-buttons (+sym_run_hold) +event_walk))
		(. (ui-radio-bar *mode* (+sym_full_auto +sym_semi_auto +sym_manual)) :connect +event_mode)
		(ui-grid *music* (:grid_height 1 :paper :paper_toolbar2 :font :font_symbol)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))))

(ui-tool-tips *mode* '("autopilot" "it walks, you aim" "manual"))
(ui-tool-tips *music* '("prev" "play" "next"))

(defun argb (rgb)
	; (argb rgb) -> num
	;a colour of three, 0 to 1, as the render clears to
	(+ 0xff000000 (reduce (lambda (c v) (+ (* c 256) (max 0 (min 255 (n2i (* v (const (n2d 255)))))))) rgb 0)))

(defun angle-near (a)
	; (angle-near a) -> double
	;an angle brought to between -pi and pi
	(- a (* +double_2pi (floor (/ (+ a +double_pi) +double_2pi)))))

(defun line-at (i)
	; (line-at i) -> double
	;where road line i is, across x or z
	(- (* (n2d i) +block) +city_half))

(defun tile-near (k)
	; (tile-near k) -> double
	;how far tile k's middle is from the walker
	(bind '(lo hi) (city-tile-box k))
	(defq dx (- (* (+ (first lo) (first hi)) +double_1/2) wx) dz (- (* (+ (third lo) (third hi)) +double_1/2) wz))
	(sqrt (+ (* dx dx) (* dz dz))))

(defun block-near (b)
	; (block-near b) -> double
	;how far block b's middle is from the walker
	(defq dx (- (+ (line-at (% b +blocks)) (const (* +block +double_1/2))) wx)
		dz (- (+ (line-at (/ b +blocks)) (const (* +block +double_1/2))) wz))
	(sqrt (+ (* dx dx) (* dz dz))))

(defun kits-want ()
	; (kits-want) -> (bi0 bj0 bi1 bj1)
	;the blocks round the walker's own, +kit_near either way, whose kits
	;are wanted
	(defq bi (max 0 (min (dec +blocks) (n2i (floor (/ (+ wx +city_half) +block)))))
		bj (max 0 (min (dec +blocks) (n2i (floor (/ (+ wz +city_half) +block))))))
	(list (max 0 (- bi +kit_near)) (max 0 (- bj +kit_near))
		(min (dec +blocks) (+ bi +kit_near)) (min (dec +blocks) (+ bj +kit_near))))

(defun jobs-order ()
	;the tiles not yet made, the nearest first, the badlands after the
	;nearest few
	(. jobs :order (# (cond
		((= (defq k (getf %0 +city_job_num)) +bad_job) (const (n2d 600)))
		((>= k +kit_job) (block-near (- k +kit_job)))
		((>= k +build_job) (+ (tile-near (- k +build_job)) +double_1))
		((tile-near k))))))

(defun kits-update ()
	;the kits of the blocks wanted asked for if not yet; once they are all
	;made, they are those drawn; those made far off let go
	(bind '(bi0 bj0 bi1 bj1) (defq want (kits-want)))
	(defq asks (list) all :t)
	(each! (lambda (got)
			(defq bi (% (!) +blocks) bj (/ (!) +blocks))
			(and (<= bi0 bi bi1) (<= bj0 bj bj1)
				(cond
					((eql got :t))
					((eql got :asked) (setq all :nil))
					(:t (setq all :nil)
						(elem-set kits (!) :asked)
						(push asks (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num (+ +kit_job (!))))))))
				(when (and (eql got :t)
						(or (< bi (- bi0 +kit_keep)) (> bi (+ bi1 +kit_keep)) (< bj (- bj0 +kit_keep)) (> bj (+ bj1 +kit_keep))))
					(. render :unmesh (+ city_ids +mesh_kit (!)))
					(elem-set kits (!) :nil)))
		(list kits))
	(when (nempty? asks) (. jobs :add asks) (jobs-order))
	(if all (setq kit_shown want)))

(defun auto-next ()
	;the junction the autopilot walks to next from the one it is at, any
	;way but back unless there is no other, never onto the city's edge
	(bind '(i j) auto_to)
	(defq ways (filter (lambda ((di dj))
			(defq ni (+ i di) nj (+ j dj))
			(and (< 0 ni +blocks) (< 0 nj +blocks)
				(nand auto_from (= ni (first auto_from)) (= nj (second auto_from)))))
		'((1 0) (-1 0) (0 1) (0 -1))))
	(if (empty? ways) (setq ways (list (list (- (first auto_from) i) (- (second auto_from) j)))))
	(bind '(di dj) (elem-get ways (random (length ways))))
	(setq auto_from auto_to auto_to (list (+ i di) (+ j dj))))

(defun place-start ()
	;the walker at a junction near the middle of the seed's, still, facing
	;the way it walks first
	(bind '(a b) (rnd-picks (+ seed 1) 2))
	(defq i (+ (/ +blocks 4) (n2i (* a (const (n2d (/ +blocks 2)))))) j (+ (/ +blocks 4) (n2i (* b (const (n2d (/ +blocks 2)))))))
	(setq wx (line-at i) wz (line-at j) speed +double_0 pace_at +double_0 fall_at :nil step_said 0 pitch +double_0
		auto_from :nil auto_to (list i j))
	(auto-next)
	(setq legs (atan2 (- (line-at (first auto_to)) wx) (- wz (line-at (second auto_to)))) body legs))

(defun city-map ()
	; (city-map) -> canvas
	;the plan as a picture for the glass to see the streets by: its first
	;row the lanes of each line across x, its second those across z, then a
	;row of blocks a row, each its ground's kind, each in 16 steps of grey
	(bind '(lanes_x lanes_z _ grounds _ _) plan)
	(defq c (Canvas (inc +blocks) (+ +blocks 2) 1)
		put (lambda (x y v) (. c :set_color (+ 0xff000000 (* (* v 16) 0x10101))) (. c :plot x y)))
	(each (lambda (v) (put (!) 0 v)) lanes_x)
	(each (lambda (v) (put (!) 1 v)) lanes_z)
	(each (lambda (g) (put (% (!) +blocks) (+ 2 (/ (!) +blocks)) (n2i g))) grounds)
	(. (shader-strip-picture c) :swap +swap_write))

(defun city-set (new_name)
	;the city of a name: its seed and plan, the tiles it has none of yet,
	;numbers of their own, the last's let go of, and a farm to make them,
	;the nearest first
	(when city_ids
		(each (lambda (got) (if got (. render :unmesh (+ city_ids (!))))) had)
		(each (lambda (got) (if got (. render :unmesh (+ city_ids +mesh_built (!))))) built)
		(each (lambda (got) (if (eql got :t) (. render :unmesh (+ city_ids +mesh_kit (!))))) kits)
		(if bad_had (. render :unmesh (+ city_ids (* +tiles +tiles)))))
	(setq city_ids (if city_ids (+ city_ids +city_meshes) +mesh_city))
	(setq name new_name seed (rnd-name-seed name) plan (city-plan seed)
		city_pic (city-map) waves (apply (const doubles) (elem-get plan 4))
		had (map! (const (lambda () :nil)) '() 0 (* +tiles +tiles)) built (cat had) bad_had :nil
		kits (map! (const (lambda () :nil)) '() 0 (* +blocks +blocks)) kit_shown :nil)
	(. *name* :set_text name)
	;the farm, made the first time; after it the same farm, its jobs
	;dropped and its answers sent to a new mailbox, (:reply_to), so nothing
	;it was making for the last city comes in as this one's
	(cond
		(jobs
			(elem-set select +select_reply (mail-mbox))
			(. (. jobs :reply_to (elem-get select +select_reply)) :restart))
		((setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task)
			(elem-get select +select_reply) '(8 2) :t))))
	(. jobs :add (map! (lambda ()
			(setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num (!))))
		'() 0 (* +tiles +tiles)))
	(. jobs :add (map! (lambda ()
			(setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num (+ +build_job (!)))))
		'() 0 (* +tiles +tiles)))
	(. jobs :add (list (setf-> (str-alloc +city_job_size) (+city_job_seed seed) (+city_job_num +bad_job))))
	(jobs-order))

(defun walk-steps (dt seconds want)
	; (walk-steps dt seconds want)
	;the pace on: once a step's sound has begun, its foot comes down as the
	;sound has it, +step_lead on, the rest of the step paced to it whatever
	;the speed; and the sound begun as the next foot is that far off
	(cond
		(fall_at
			(defq k (min +double_1 (/ (- seconds fall_start) (- fall_at fall_start))))
			(setq pace_at (+ fall_from (* k (- (n2d step_said) fall_from))))
			(when (>= k +double_1)
				(setq pace_at (n2d step_said) fall_at :nil fell_at seconds)
				;stood still once the foot is down, if no more is wanted
				(if (= want +double_0) (setq speed +double_0))))
		((> (abs speed) +double_0)
			(setq pace_at (+ pace_at (/ (* (abs speed) dt) +stride)))
			(defq next (inc (n2i (floor pace_at))))
			(when (<= (/ (* (- (n2d next) pace_at) +stride) (abs speed)) +step_lead)
				(setq step_said next fall_from pace_at fall_start seconds fall_at (+ seconds +step_lead))
				(if step_sounds (audio-play-rpc (elem-get step_sounds (logand (inc next) 1)) (if (odd? next) (neg +step_pan) +step_pan) +step_loud))))))

(defun walk (dt seconds)
	; (walk dt seconds)
	;the walker on: its legs, by the arrow keys or the autopilot, its body
	;to where the pointer is, or the autopilot's look about, and its steps
	(defq want +double_0 turn +double_0)
	(cond
		((eql mode :manual)
			;the arrows, or W A S D
			(if (or (find +sc_up held) (find +sc_w held)) (setq want +walk_most))
			(if (or (find +sc_down held) (find +sc_s held)) (setq want (neg +walk_back)))
			(if (or (find +sc_left held) (find +sc_a held)) (setq turn (neg +leg_turn)))
			(if (or (find +sc_right held) (find +sc_d held)) (setq turn +leg_turn))
			;walking with no turn held, the legs step round to line up with the
			;body, so the way gone to, or backed away from, is the middle of
			;the view, slower the nearer they are
			(when (and (/= want +double_0) (= turn +double_0))
				(defq off (angle-near (- body legs)))
				(setq turn (* (if (< off +double_0) (neg +leg_turn) +leg_turn) (min +double_1 (* (abs off) +double_4))))))
		(:t ;the autopilot: to the junction it walks to, turning first, slow
			;while the way is far off its legs
			(defq tx (line-at (first auto_to)) tz (line-at (second auto_to)) dx (- tx wx) dz (- tz wz))
			(when (< (+ (* dx dx) (* dz dz)) (const (* +auto_there +auto_there)))
				(auto-next)
				(setq tx (line-at (first auto_to)) tz (line-at (second auto_to)) dx (- tx wx) dz (- tz wz)))
			(defq off (angle-near (- (atan2 dx (neg dz)) legs)))
			(setq turn (* (if (< off +double_0) (neg +leg_turn) +leg_turn) (min +double_1 (* (abs off) +double_4)))
				want (* +walk_most (max +double_0 (cos (min (abs off) +double_hpi)))))))
	(setq legs (angle-near (+ legs (* turn dt)))
		speed (if (> want speed) (min want (+ speed (* +walk_up dt))) (max want (- speed (* +walk_down dt)))))
	;a step under way is always finished, its foot set down
	(and (or fall_at (> pace_at (floor pace_at))) (< (abs speed) +step_least)
		(setq speed (if (< want +double_0) (neg +step_least) +step_least)))
	(defq edge (- +city_half +edge_keep))
	(setq wx (max (neg edge) (min edge (+ wx (* (sin legs) speed dt))))
		wz (max (neg edge) (min edge (- wz (* (cos legs) speed dt)))))
	(walk-steps dt seconds want)
	;the body: to the pointer, so long as it is over the picture, faster the
	;further it is off, else the autopilot's look about, either side of the
	;legs' way
	(defq to_yaw +double_0 to_pitch +double_0)
	(cond
		((eql mode :auto)
			(setq to_yaw (angle-near (- (+ legs (* (const (n2d 0.6)) (sin (* seconds (const (n2d 0.21)))))) body))
				to_pitch (- (* (const (n2d -0.06)) (+ +double_1 (sin (* seconds (const (n2d 0.13)))))) pitch)))
		(stick
			(defq spread_x (view-spread +spread_y (first size) (second size)))
			(setq to_yaw (atan2 (* (first stick) spread_x) +double_1) to_pitch (atan2 (* (second stick) +spread_y) +double_1))))
	(defq most (* +body_turn dt))
	(setq body (angle-near (+ body (max (neg most) (min most (* to_yaw +body_follow dt)))))
		pitch (max +look_down (min +look_up (+ pitch (max (neg most) (min most (* to_pitch +body_follow dt)))))))
	;turned too far from the legs, the body held and the legs stepping round
	;to follow
	(defq twist (angle-near (- body legs)))
	(when (> (abs twist) +twist_most)
		(defq over (if (> twist +double_0) (- twist +twist_most) (+ twist +twist_most)))
		(setq body (angle-near (- body over)))
		(unless (eql mode :manual) (setq legs (angle-near (+ legs (* over +double_1/2)))))
		(if (eql mode :manual) (setq legs (angle-near (+ legs (* (if (> twist +double_0) +leg_turn (neg +leg_turn)) dt)))))))

(defun day-now (seconds)
	; (day-now seconds)
	;the day as it is, so many seconds on from where it started, slowed; the
	;slider where it is, unless a hand has had it in the last second
	(defq at (+ (/ seconds +day_slow) day_start) at (- at (* +day_total (floor (/ at +day_total)))))
	(setq day_at at)
	(and (> (- (pii-time) day_dragged) 1000000)
		(/= (get :value *day*) (defq v (n2i (/ (* at +day_steps) +day_total))))
		(def (. *day* :dirty) :value v))
	(bind '(s m l h a d & n) (day-state at))
	(setq sun_at s moon_way m sun l haze h above a daylight d night n))

(defun kit-hole ()
	; (kit-hole) -> doubles
	;where the kits are drawn, (x0 z0 x1 z1), and the far buildings not;
	;none, a hole the wrong way round, if none are
	(cond
		(kit_shown
			(bind '(bi0 bj0 bi1 bj1) kit_shown)
			(doubles (line-at bi0) (line-at bj0) (line-at (inc bi1)) (line-at (inc bj1))))
		((const (doubles +double_1 +double_1 +double_0 +double_0)))))

(defun sun-on-gpu? ()
	; (sun-on-gpu?) -> :nil | :t
	;are the frames drawn by the GPU, so the light's maps can be passes of one
	(and (eql (. render :mode) :gpu) (eql (get :kind render) :gpu)
		(not (get :parked render)) (not (get :no_gpu render)) :t))

(defun sun-casts (lens hole)
	; (sun-casts lens hole) -> draws
	;every building made into a map of the light of this view: those far
	;off, let go in the hole, and the kits
	(defq vals (list (list 'sun_lens lens) (list 'hole hole)) out (list))
	(each (lambda (got) (if got (push out (list (+ city_ids +mesh_built (!)) vals '() '() sun_files)))) built)
	(each (lambda (got) (if (eql got :t) (push out (list (+ city_ids +mesh_kit (!)) vals '() '() sun_files)))) kits)
	out)

(defun sun-passes (eye forward hole)
	; (sun-passes eye forward hole) -> passes
	;the light's two maps as passes before the frame, if they are to be
	;drawn again: the light's way not low, the frames the GPU's, and the
	;walker gone +sun_moved, the light turned, +sun_every gone or the kits
	;changed. Else none, and sun_drawn :nil if they are off
	(defq now (pii-time))
	(cond
		((nand (sun-on-gpu?) (> (second sun) +sun_low))
			(setq sun_drawn :nil) '())
		((or (not sun_drawn) (nql hole sun_hole) (> (- now sun_time) +sun_every)
				(< (nums-dot sun sun_way) +sun_turned)
				(> (nums-dot (defq moved (nums-sub eye sun_from)) moved) (* +sun_moved +sun_moved)))
			(defq level (vec-norm (doubles (first forward) +double_0 (third forward)))
				wide (sun-lens eye sun +sun_size +sun_deep +sun_texels)
				near (sun-lens (nums-add eye (nums-scale level (* +near_size +near_ahead))) sun +near_size +near_deep +near_texels))
			(setq sun_drawn (list wide near) sun_from (cat eye) sun_way (cat sun) sun_time now sun_hole hole)
			(list (list "sun" +sun_texels +sun_texels :nil (sun-casts wide hole))
				(list "near" +near_texels +near_texels :nil (sun-casts near hole))))
		('())))

(defun draw-frame ()
	;the city as the walker sees it, and the sky
	(defq now (pii-time) dt (min +double_1/10 (/ (n2d (- now frame_last)) +second)))
	;held, nothing moves and the clock waits
	(unless walking (setq began (+ began (- now frame_last)) dt +double_0))
	(setq frame_last now)
	(defq seconds (/ (n2d (- now began)) +second))
	(walk dt seconds)
	(day-now seconds)
	;the eye in the cockpit, dipping and swaying as the steps go, jolted as
	;each foot comes down
	(defq step (- pace_at (floor pace_at)) foot (- +double_1 (abs (- (* step +double_2) +double_1)))
		cp (cos pitch) jolt (* +jolt (max +double_0 (- +double_1 (/ (- seconds fell_at) +jolt_for))))
		side (* +sway (sin (* pace_at +double_pi)))
		eye (doubles (+ wx (* (cos legs) side)) (- (+ (city-height plan wx wz) +eye_high) (* +dip (- +double_1 foot) (min +double_1 (/ (abs speed) +double_2))))
			(+ wz (* (sin legs) side)))
		lp (- pitch jolt) clp (cos lp)
		forward (doubles (* (sin body) clp) (sin lp) (neg (* (cos body) clp)))
		right (vec-norm (doubles (neg (third forward)) +double_0 (first forward)))
		up (vec-cross-3d right forward)
		spread_x (view-spread +spread_y (first size) (second size))
		look (view-look right up forward)
		lens (view-lens spread_x +spread_y +near +far :reversed)
		view (view-matrix lens look eye)
		sides (view-sides forward right up spread_x +spread_y)
		pixel (/ (* +double_2 +spread_y) (n2d (second size)))
		vvals (list (list 'lens view) (list 'eye eye))
		;the hole the kits are drawn in, where the far buildings are not
		hole (kit-hole)
		;the light's maps, drawn again first if they are to be, and their
		;views, pictures and how they are read
		passes (sun-passes eye forward hole)
		lenses (ifn sun_drawn (list (mat4x4-unity) (mat4x4-unity)))
		spics (if sun_drawn '("p sun" "p near") (list sun_blank sun_blank))
		svals (list (list 'sun_lens (first lenses)) (list 'near_lens (second lenses))
			(list 'sun_push (/ (* +sun_push +sun_size) (n2d +sun_texels)))
			(list 'near_push (/ (* +sun_push +near_size) (n2d +near_texels))))
		vvals (cat vvals svals)
		bvals (cat (list (list 'lens view) (list 'eye eye) (list 'hole hole)) svals)
		pvals (list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'haze haze)
			(list 'eye eye) (list 'pixel pixel) (list 'night night)
			(list 'sun_on (if sun_drawn +double_1 +double_0))
			(list 'sun_texels (n2d +sun_texels)) (list 'sun_bias (/ +sun_size (* (n2d +sun_texels) +sun_deep)))
			(list 'near_texels (n2d +near_texels)) (list 'near_bias (/ +near_size (* (n2d +near_texels) +near_deep))))
		draws (list))
	;the buildings' own: the waves of the ground the glass sees, and the
	;city's map
	(defq bpvals (cat pvals (list (list 'waves waves))) bpics (cat spics (list city_pic)))
	;the tiles come, those in view, and the badlands
	(each (lambda (got)
			(when got
				(bind '(lo hi) (city-tile-box (!)))
				(if (view-box? sides eye lo hi) (push draws (list (+ city_ids (!)) vvals pvals spics)))))
		had)
	(if bad_had (push draws (list (+ city_ids (* +tiles +tiles)) vvals pvals spics)))
	;the buildings of the tiles in view
	(each (lambda (got)
			(when got
				(bind '(lo hi) (city-buildings-box (!)))
				(if (view-box? sides eye lo hi) (push draws (list (+ city_ids +mesh_built (!)) bvals bpvals bpics *built_files*)))))
		built)
	;the kits of the blocks round, those in view
	(when kit_shown
		(bind '(bi0 bj0 bi1 bj1) kit_shown)
		(each! (lambda ()
				(defq bi (+ bi0 (% (!) (inc (- bi1 bi0)))) bj (+ bj0 (/ (!) (inc (- bi1 bi0)))) b (+ bi (* bj +blocks))
					lo (doubles (line-at bi) (neg +wave_high) (line-at bj))
					hi (doubles (line-at (inc bi)) +tallest (line-at (inc bj))))
				(and (eql (elem-get kits b) :t) (view-box? sides eye lo hi)
					(push draws (list (+ city_ids +mesh_kit b) bvals bpvals bpics *built_files*))))
			'() 0 (* (inc (- bi1 bi0)) (inc (- bj1 bj0)))))
	(def render :clear (argb haze))
	(sub-frames-frame render (cat draws
		;the sky, at the back, after all that hides it
		(list (list +mesh_sky '()
			(list (list 'forward forward) (list 'right right) (list 'up up)
				(list 'spread (doubles spread_x +spread_y)) (list 'sun sun_at) (list 'haze haze) (list 'above above)
				(list 'moon moon_way) (list 'night night) (list 'time seconds) (list 'starry +double_1))
			'() sky_files)))
		passes sub_frames frames +mesh_sky)
	(++ frames))

(defun set-size (wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given
	(bind '(w h) wanted)
	;no bigger than the screen has room for with the window's title and
	;toolbars, its shape kept, (view-room); its border and shadow may be
	;off the screen
	(defq edge (+ (abs (get :border *window*)) (get :shadow *window*)))
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(bind '(& wh) (. *window* :want_size))
	(bind '(w h) (view-room w h 0 (- wh h edge edge)))
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(bind '(x y) (. *window* :get_pos))
	(bind '(& wh) (. *window* :want_size))
	(bind '(x y ww wh) (view-fit x y (+ w edge edge) wh edge))
	(. *window* :change_dirty x y ww wh)
	(. (ifn shown *canvas*) :change 0 0 w h)
	(. *window* :layout)
	(setq want (if (and (= w (first wanted)) (= h (second wanted))) wanted (list w h))))

(defun set-zoom (at)
	; (set-zoom at)
	;the view the size of +sizes at, a size up or down, none past the ends
	(setq zoom (max 0 (min (dec (length +sizes)) at)))
	(set-size (elem-get +sizes zoom)))

(defun new-canvas ()
	;a canvas of the size wanted, if that is not the size there is, not on
	;show till a frame of it is whole
	(unless (eql want size)
		(unless shown (setq shown *canvas*))
		(setq *canvas* (make-canvas want) size want)
		(. render :canvas *canvas*)))

(defun show-canvas ()
	;a frame of the new canvas is whole: it goes on show, the old let go of
	(.-> shown :sub :free)
	(. *backdrop* :add_child *canvas*)
	(bind '(w h) size)
	(. *canvas* :change 0 0 w h)
	(. *window* :layout)
	(setq shown :nil))

(defun walk-show ()
	;the walk's button a filled circle while it walks, to hold it, a circle
	;while it is held
	(defq button (first (. *walk* :children)))
	(. button :set_text (num-to-utf8 (if walking +sym_run_hold +sym_run_go)))
	(def button :tip_text (if walking "hold the walk" "walk on"))
	(.-> *window* :layout :dirty_all))

(defun music-show ()
	;the play button a pause while the music is on
	(defq play (second (. *music* :children)) on (. music :title))
	(. play :set_text (num-to-utf8 (if on +sym_media_pause +sym_media_play)))
	(def play :tip_text (if on "pause" "play")))

(defun config-default ()
	(scatter (Emap) :version +config_version :name name :mode :auto :music :t
		:gpu_rung +sub_frames_rungs :place :nil :walking :t :day 60))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun config-save ()
	;where the walker is, the ways its legs and body face and how far up it
	;looks, in thousandths, so the same name goes on from there, the junction
	;the autopilot walks to, and the time of day
	(scatter *config* :name name :mode mode :zoom zoom :music music_on
		:gpu_rung (. (. ladder :gpu) :rung) :walking walking :day (n2i day_at)
		:place (cat (map (# (n2i (* %0 +thousand))) (list wx wz legs body pitch)) auto_to))
	(config-keep +config_file *config*))

(defun next-frame ()
	;the next frame, if the last is whole
	(unless (. render :busy)
		(defq start (pii-time))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start))))

(defun pace ()
	(if (eql (get :kind render) :gpu) +pace_gpu +pace))

(defun main ()
	;one of it on this system, ./app.lisp: what is sent to it is not read
	(defq service (mail-declare (mail-mbox) "@Armour" "Armour 1.0"))
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* +ground_vertex +ground_lit)
		step_sounds (map (const audio-add-rpc) +step_files)
		step_sounds (if (every (const num?) step_sounds) step_sounds))
	(def render :clear +argb_black)
	(. render :mesh +mesh_sky (sky-verts) (first sky_files))
	(setq sun_blank (shader-strip-picture (.-> (Canvas 1 1 1) (:fill +argb_black) (:swap +swap_write))))
	(config-load)
	;the GPU's ladder, the sub-frames' rungs only, from where it was left
	(setq ladder (Details 0 +sub_frames_rungs 0 (. *config* :find :gpu_rung) +rate_least +rate_most)
		sub_frames (sub-frames-rung (. (. ladder :gpu) :rung)) day_start (n2d (. *config* :find :day))
		mode (if (find (. *config* :find :mode) modes) (. *config* :find :mode) :auto))
	(. *mode* :set_selected (find mode modes))
	(city-set (. *config* :find :name))
	(place-start)
	(when (defq place (. *config* :find :place))
		(bind '(x z l b p i j) place)
		(setq wx (/ (n2d x) +thousand) wz (/ (n2d z) +thousand)
			legs (/ (n2d l) +thousand) body (/ (n2d b) +thousand) pitch (/ (n2d p) +thousand)
			auto_from :nil auto_to (list i j)))
	(jobs-order)
	(setq walking (. *config* :find :walking))
	(walk-show)
	;the size it was left at, fitted to the room the screen has, the
	;smallest too, (view-room)
	(set-zoom (ifn (. *config* :find :zoom) 0))
	;the user's Jukebox favourites behind it, if it had them on
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(. *window* :open)
	(setq due (+ (pii-time) +timer_rate) frame_last (pii-time))
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out is whole: the next at once if it took a
				;tick or more
				(and (not (. render :busy)) (>= (- (pii-time) given) (max +timer_rate (* frame_took (pace))))
					(next-frame)))
			((. music :mail idx msg))
			((= idx +select_task)
				(if jobs (. jobs :launched msg)))
			((= idx +select_reply)
				;a tile made, of this city, its mesh given to the render and
				;drawn from the next frame; the rest put in order again
				(when (and jobs (defq out (. jobs :answered msg)))
					(when (= (getf msg +city_reply_seed) seed)
						(defq k (getf msg +city_reply_num) mesh (push (floats) (slice msg +city_reply_data -1)))
						(cond
							((= k +bad_job)
								(. render :mesh (+ city_ids (* +tiles +tiles)) mesh +ground_vertex)
								(setq bad_had :t))
							((>= k +kit_job)
								;a block's kit, meshed only if it is still wanted
								(defq b (- k +kit_job))
								(when (eql (elem-get kits b) :asked)
									(. render :mesh (+ city_ids +mesh_kit b) mesh +building_vertex)
									(elem-set kits b :t)
									(kits-update)))
							((>= k +build_job)
								(. render :mesh (+ city_ids +mesh_built (- k +build_job)) mesh +building_vertex)
								(elem-set built (- k +build_job) :t))
							(:t (. render :mesh (+ city_ids k) mesh +ground_vertex)
								(elem-set had k :t))))
					(jobs-order)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-zoom (inc zoom)))
					((= id +event_min) (set-zoom (dec zoom)))
					;the GUI resized, the size it is set to fitted again, (view-room)
					((= id +event_layout) (set-zoom zoom))
					((= id +event_name)
						;a name, the city of it from its start
						(defq typed (get :clear_text *name*))
						(when (nempty? (rnd-name-key typed))
							(city-set typed)
							(place-start)
							(jobs-order)))
					((= id +event_walk)
						;held or let go, and the place kept at once
						(setq walking (not walking))
						(walk-show)
						(config-save))
					((= id +event_mode)
						(setq mode (elem-get modes (. *mode* :get_selected)))
						;the autopilot takes over at the junction nearest
						(unless (eql mode :manual)
							(setq auto_from :nil auto_to (list
								(max 1 (min (dec +blocks) (n2i (floor (+ (/ (+ wx +city_half) +block) +double_1/2)))))
								(max 1 (min (dec +blocks) (n2i (floor (+ (/ (+ wz +city_half) +block) +double_1/2)))))))))
					((= id +event_day)
						(setq day_dragged (pii-time)
							day_start (- (/ (* (n2d (get :value *day*)) +day_total) +day_steps)
								(/ (n2d (- (pii-time) began)) (* +second +day_slow)))))
					;the keys held, for the walk, and passed on, to the name
					((= (defq type (getf msg +ev_msg_type)) +ev_type_key_down)
						(defq key (getf msg +ev_msg_key_scode))
						(unless (find key held) (push held key))
						(. *window* :event msg))
					((= type +ev_type_key_up)
						(defq key (getf msg +ev_msg_key_scode))
						(if (defq at (find key held)) (setq held (erase held at (inc at))))
						(. *window* :event msg))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_music)
						(setq music_on (not (. music :title)))
						(if music_on (. music :start) (. music :stop))
						(music-show))
					;the pointer over the picture is where the body turns to, and
					;off it, none
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_mouse))
						(bind '(w h) size)
						(setq stick (list (- (/ (n2d (* 2 (getf msg +ev_msg_mouse_rx))) (n2d w)) +double_1)
							(- +double_1 (/ (n2d (* 2 (getf msg +ev_msg_mouse_ry))) (n2d h)))))
						(. *window* :event msg))
					((and (= (getf msg +ev_msg_target_id) (. *canvas* :get_id))
							(= (getf msg +ev_msg_type) +ev_type_exit))
						(setq stick :nil)
						(. *window* :event msg))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last frame is not still out
				(defq start (pii-time))
				(next-frame)
				(defq took (- (pii-time) start))
				(. ladder :frame (* took (pace)) (get :took render))
				(setq due (max (+ due (max +timer_rate (* took (pace)))) (pii-time)))
				(mail-timeout (elem-get select +select_timer) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)) made (+ (reduce (# (if %1 (inc %0) %0)) had 0) (reduce (# (if %1 (inc %0) %0)) built 0))
						clock (n2i (day-clock day_at)))
					(if (. ladder :fit rate) (setq sub_frames (sub-frames-rung (. (. ladder :gpu) :rung))))
					(if jobs (kits-update))
					(. *status* :set_text (cat (str rate) " frames a second, "
							(pad (str (/ clock 60)) 2 "0") ":" (pad (str (% clock 60)) 2 "0") ", "
							(str (n2i (abs speed))) " m/s, " (. render :how)
							(if (< made (const (* 2 +tiles +tiles))) (cat ", " (str made) " of " (str (const (* 2 +tiles +tiles))) " made") "")
							(sub-frames-status render sub_frames)
							(if (defq song (. music :title)) (cat ", " song) "")))
					(setq frames 0 since now)
					(if jobs (. jobs :refresh 30000000))))))
	(config-save)
	(if step_sounds (each (const audio-remove-rpc) step_sounds))
	(. music :stop)
	(if jobs (. jobs :close))
	(. render :close)
	(setq service :nil)
	(. *window* :close))
