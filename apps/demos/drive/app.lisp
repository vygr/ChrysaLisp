(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "service/lock/app.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/vp.inc")
(import "lib/gpu/shapes.inc")
(import "lib/gpu/day.inc")
(import "./chunk.inc")
(import "apps/media/jukebox/music.inc")

;Race circuits in a land made as it is seen. A circuit is made of a name,
;circuit.inc, any name the user types or one of those the app names, and
;the land round it and the road of it are chunks, chunk.inc, made by a
;farm of children on this machine's nodes as they come into view, the
;nearest ahead first, and kept. The land is a tree of chunks, fine near
;the eye and coarser each time further out, to the horizon: a chunk is
;drawn finer once all four of its finer ones have come, so there is never
;a hole. Only what is in view is drawn, lib/math/view.inc. The eye rides
;round the circuit; the sky and the light are of the time of day,
;lib/gpu/day.inc, which goes on and is dragged to another, the moon
;opposite the sun.

(enums +event +event_user
	(enum circuit name prev music next day ride))

;the timer is last, what is first in the list is what is read first, and
;a frame can take longer than a tick
(enums +select 0
	(enum main tip task reply music music_song music_tick timer))

;the frame's two sizes, the min and max buttons
(defq +small ''(640 480) +large ''(1024 768))

(defq +timer_rate (/ 1000000 60)
	;how high the frame is at a distance of 1, its width of its shape, and
	;how near and far it sees
	+spread_y (n2d 0.42) +near +double_1 +far (n2d 9000)
	land_files (list (cat *app_root* "land_vertex.shader") (cat *app_root* "land_lit.shader"))
	road_files (list (cat *app_root* "road_vertex.shader") (cat *app_root* "road_lit.shader"))
	tree_files (list (cat *app_root* "tree_vertex.shader") (cat *app_root* "tree_lit.shader"))
	sky_files (list "lib/gpu/shaders/sky_vertex.shader" "lib/gpu/shaders/day_sky.shader")
	moon_files (list "lib/gpu/shaders/moon_vertex.shader" "lib/gpu/shaders/moon_lit.shader")
	;the sky's mesh, the moon's, and the chunks' from the next on
	+mesh_sky 1 +mesh_moon 2 +mesh_chunks 100 mesh_next +mesh_chunks
	;the moon, opposite the sun, lib/gpu/day.inc: how far, in front of the
	;sky, whose depth is a step short of the far plane's, which a moon much
	;further than this is behind, and behind the land near by, how big,
	;how it leans and how fast it turns, a second, its map, and the sky's
	;brightness it is seen through
	+moon_far (n2d 4000) +moon_size (n2d 306) +moon_lean (n2d 0.12) +moon_turn (n2d 0.02) moon_map :nil
	+sky_bright (n2d 1.5)
	;the land's tree: the level of its roots, the four of them round the
	;middle; how near a chunk is split, its nearest edge across the land,
	;of its size; the level from which a chunk with children still to come
	;is asked for too, to cover them; and from how far a chunk is brought
	;to the level up, and is all of it, of how near that one is split: so
	;its four are its own shape by when they are let go of for it
	+root_level (dec +chunk_levels) +roots ''((-1 -1) (0 -1) (-1 0) (0 0)) +quads ''((0 0) (1 0) (0 1) (1 1))
	+split (n2d 1.3) +cover_level 1 +morph_from (n2d 0.6) +morph_to (n2d 0.95) +morph_never (n2d 1000000000)
	;how far a job behind the eye counts, past any ahead; and how many
	;bytes of meshes are kept at most, the furthest not drawn let go of
	+behind (n2d 100000) +cache_most 160000000
	;how far ahead of any land the pieces of the road are
	+road_first (n2d 1000000)
	;the ride: how fast, how high the eye is over the road, and how far
	;ahead it looks
	+ride_speed (n2d 38) +eye_over (n2d 1.6) +look_ahead (n2d 30) +look_over (n2d 0.6)
	;how far before the start line the ride starts
	+start_before (n2d 60)
	;how far below the eye the headlights are, how much of night it is when
	;they come on, and how quickly they come on full
	+lamp_under (n2d 0.9) +lamps_from (n2d 0.15) +lamps_rise (n2d 3)
	;a second, of (pii-time)
	+second (n2d 1000000) +channel_most (n2d 255)
	;the map: how big, how far in from the corner, the margin round the
	;plan, the colours of its back, the road's edge, the road, the gravel
	;and the start, how wide the road is drawn at least, and of the eye
	;and the cone of its look, how big, how long and how wide; how many
	;frames between redrawing the eye; how far either way of a crossing
	;the road over is drawn again on top; how far across the road the
	;start's bar reaches, of its width; a bridge's edge, red as its
	;parapets; a tunnel's road, dim, and the dashes along it, how long and
	;how far apart in samples, and how wide of the road
	+map_part 3 +map_in 10 +map_margin (n2d 10) +map_back 0x60000000 +map_edge 0xc0202020
	+map_road 0xe0d8d8d8 +map_gravel 0xc0c8b48a +map_start 0xffe03030 +map_road_least (n2d 1.2)
	+map_dot 3.0 +map_cone 20.0 +map_cone_wide 0.45 +map_eye 0xffff5030 +map_look 0x70ffd040
	+map_every 6 +map_over 40 +map_start_wide (n2d 0.9)
	+map_bridge 0xffd03030 +map_tunnel 0xf0383838 +map_dash 6 +map_dash_apart 12 +map_dash_wide 0.45
	;the map's scale and where the plan's corner is, of the circuit, and
	;how big it is, of the picture's height
	map_scale +double_1 map_at (doubles +double_0 +double_0) map_px (/ (second +small) +map_part)
	;the circuit, its seed, and how far round it the ride is
	circuit :nil seed 0 ride +double_0
	;the chunks known, by key: (state mid kind level x z box bytes trees),
	;its trees' mesh the number after its own, :t if it has trees; state
	;:out while a child makes it, :mesh once it is the render's; the
	;keys of those asked by their mesh numbers; the bytes of the meshes
	chunks (Fmap 101) outs (Fmap 101) mesh_bytes 0
	;the eye, its ways, and the view's sides
	eye (doubles +double_0 +double_0 +double_0) forward (doubles +double_0 +double_0 +double_1)
	right (doubles +double_1 +double_0 +double_0) up (doubles +double_0 +double_1 +double_0)
	;the day: how many times slower it goes than lib/gpu/day.inc's, so the
	;light is much the same for a lap; where in it it started, where it is,
	;when a hand last had its slider, and what it is, (day-state)
	+day_slow (n2d 8)
	day_start +double_0 day_at +double_0 day_dragged 0
	sun_at (doubles +double_0 +double_1 +double_0) moon_way (doubles +double_0 +double_1 +double_0)
	sun sun_at haze (doubles +double_1 +double_1 +double_1) above haze daylight haze shine haze night +double_0
	select :nil id :t render :nil jobs :nil frames 0 since (pii-time) began (pii-time) moved (pii-time)
	given 0 frame_took 0 due 0
	want +small size +small shown :nil
	music :nil music_on :t
	;is the ride held still
	riding :t
	*config* :nil +config_version 1 +config_file (cat (get :home *env*) "drive.tre"))

(defun map-canvas (px)
	; (map-canvas px) -> canvas
	;a canvas for the map, px each way, clear, its edges smooth
	(.-> (Canvas px px 1) (:fill 0) (:set_canvas_flags +canvas_flag_antialias) (:swap +swap_write)))

(defun make-canvas (size)
	; (make-canvas size) -> canvas
	;its pixels in shared memory if the host has it, the nodes of this
	;machine then draw on them, a strip each; every pixel of a frame is
	;drawn, so it is opaque; black till the first
	(bind '(w h) size)
	(.-> (ifn (canvas-shared w h 1) (Canvas w h 1))
		(:fill +argb_black)
		(:set_flags +view_flag_opaque +view_flag_opaque)
		(:swap +swap_write)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Drive" (+sym_close +sym_max +sym_min) +event_close)
	;the circuits the app names, any other by its name, the music, and how
	;it goes, short, so the row is never wider than the frame: the song's
	;name is the play button's tip
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-radio-bar *circuits* ("Round the Bend" "Hairpin Hill" "Ridge") (:font :font_body)) :connect +event_circuit)
		(. (ui-textfield *name* (:paper +argb_white :font :font_body :hint_text "any name..." :clear_text "" :min_width 110)) :connect +event_name)
		;the ride, held and let go, the music's buttons after
		(ui-tool-bar *ride* ()
			(ui-buttons (+sym_filled_circle) +event_ride))
		(ui-tool-bar *music* (:paper :paper_toolbar2)
			(ui-buttons (+sym_media_start +sym_media_play +sym_media_end) +event_prev))
		(ui-label *status* (:text "..." :font :font_body)))
	;the time of day, which goes on, and is dragged to another
	(. (ui-slider *day* (:value 0 :maximum 1000 :portion 1 :min_height 12)) :connect +event_day)
	(ui-backdrop *backdrop* (:style :plain :paper +argb_black :min_width (first +small) :min_height (second +small))
		(ui-element *canvas* (make-canvas +small))
		;the map in the top right over the picture, see through: the plan
		;of the circuit, and over it where the eye is and the way it looks
		(ui-element *map* (map-canvas (/ (second +small) +map_part)))
		(ui-element *marker* (map-canvas (/ (second +small) +map_part)))))

(ui-tool-tips *music* '("prev" "play" "next"))

(defun argb (rgb)
	; (argb rgb) -> argb
	(+ 0xff000000 (reduce (lambda (a c) (+ (<< a 8) (n2i (* c +channel_most)))) rgb 0)))

;;;;;;;;;;;;;;;;
; the map
;;;;;;;;;;;;;;;;

(defun map-point (x z)
	; (map-point x z) -> (x y)
	;a place of the world on the map, fixeds
	(list (n2q (+ (first map_at) (* map_scale x))) (n2q (+ (second map_at) (* map_scale z)))))

(defun map-edge (i off)
	; (map-edge i off) -> (x y)
	;the place off the middle of the road at sample i, plus to the left, on
	;the map
	(defq n (. circuit :find :n) i (% (+ i n) n) tx (elem-get (. circuit :find :txs) i) tz (elem-get (. circuit :find :tzs) i))
	(map-point (- (elem-get (. circuit :find :xs) i) (* tz off)) (+ (elem-get (. circuit :find :zs) i) (* tx off))))

(defun map-line (i0 i1 step)
	; (map-line i0 i1 step) -> path
	;the middle of the road from sample i0 to i1, every step, on the map
	(defq out (path) i i0)
	(while (<= i i1)
		(bind '(x y) (map-edge i +double_0))
		(push out x y)
		(setq i (+ i step)))
	out)

(defun marker-draw ()
	; (marker-draw)
	;where the eye is on the map, a dot, and the way it looks, a cone, seen
	;through, cleared and drawn again
	(bind '(x y) (map-point (first eye) (third eye)))
	(defq fx (n2q (first forward)) fy (n2q (third forward)) l (sqrt (+ (* fx fx) (* fy fy))))
	(if (> l 0.0) (setq fx (/ fx l) fy (/ fy l)))
	(defq tip_x (+ x (* fx +map_cone)) tip_y (+ y (* fy +map_cone))
		sx (* (neg fy) (* +map_cone +map_cone_wide)) sy (* fx (* +map_cone +map_cone_wide)))
	(.-> *marker* (:fill 0)
		(:set_color +map_look)
		(:fpoly 0.0 0.0 +winding_none_zero (list (path x y (+ tip_x sx) (+ tip_y sy) (- tip_x sx) (- tip_y sy))))
		(:set_color +map_eye)
		(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-arc x y 0.0 +fp_2pi +map_dot (path))))
		(:swap +swap_write)))

(defun map-runs (flags)
	; (map-runs flags) -> ((i0 i1) ...)
	;the runs of samples whose flag is on, one at the loop's start in two
	(defq out (list) at :nil)
	(each (lambda (f)
			(cond
				((and (> f +double_0) (not at)) (setq at (!)))
				((and (<= f +double_0) at) (push out (list at (dec (!)))) (setq at :nil))))
		flags)
	(if at (push out (list at (dec (length flags)))))
	out)

(defun map-draw ()
	; (map-draw)
	;the plan of the circuit on the map, fitted to it: a dark back, the
	;gravel, the road with a dark edge, its bridges with a red one, its
	;tunnels dim and dashed, the road over at each crossing again on top,
	;and the start; drawn the once for a circuit
	(defq xs (. circuit :find :xs) zs (. circuit :find :zs) n (. circuit :find :n)
		lox (reduce (const min) xs) hix (reduce (const max) xs) loz (reduce (const min) zs) hiz (reduce (const max) zs)
		span (max (- hix lox) (- hiz loz)) room (- (n2d map_px) (* +double_2 +map_margin)))
	(setq map_scale (/ room span)
		map_at (doubles (- (+ +map_margin (* +double_1/2 (- room (* map_scale (- hix lox))))) (* map_scale lox))
			(- (+ +map_margin (* +double_1/2 (- room (* map_scale (- hiz loz))))) (* map_scale loz))))
	(defq wide (max +map_road_least (* map_scale (. circuit :find :width))) k (n2q wide)
		step (max 1 (/ n 400)) whole (map-line 0 n step) size (n2q (n2d map_px)))
	(.-> *map* (:fill 0)
		(:set_color +map_back) (:fpoly 0.0 0.0 +winding_odd_even (list (path 0.0 0.0 size 0.0 size size 0.0 size))))
	;gravel, a wide stroke out the side of each trap
	(each (lambda ((i0 i1 side deep))
			(defq out (path) i i0 off (* (n2d side) (* +double_1/2 (. circuit :find :width))))
			(while (<= i i1)
				(bind '(x y) (map-edge i off))
				(push out x y)
				(setq i (+ i step)))
			(.-> *map* (:set_color +map_gravel)
				(:fpoly 0.0 0.0 +winding_none_zero (list (path-stroke-polyline out (* k 1.5) +join_round +cap_round +cap_round)))))
		(. circuit :find :gravel))
	(defq road (lambda (line edge)
		(.-> *map* (:set_color edge)
			(:fpoly 0.0 0.0 +winding_none_zero (list (path-stroke-polyline line (+ k (if (= edge +map_edge) 1.0 2.0)) +join_round +cap_round +cap_round)))
			(:set_color +map_road)
			(:fpoly 0.0 0.0 +winding_none_zero (list (path-stroke-polyline line k +join_round +cap_round +cap_round)))))
		bridges (chunk-bridges circuit) tunnels (first (chunk-tunnels circuit)))
	(road whole +map_edge)
	;the bridges, a red edge
	(each (lambda ((i0 i1)) (road (map-line i0 i1 1) +map_bridge)) (map-runs bridges))
	;the tunnels, the road dim, dashes along its middle
	(each (lambda ((i0 i1))
			(.-> *map* (:set_color +map_tunnel)
				(:fpoly 0.0 0.0 +winding_none_zero (list (path-stroke-polyline (map-line i0 i1 1) k +join_round +cap_butt +cap_butt))))
			(defq i i0)
			(while (<= i i1)
				(.-> *map* (:set_color +map_road)
					(:fpoly 0.0 0.0 +winding_none_zero (list (path-stroke-polyline (map-line i (min i1 (+ i +map_dash)) 1)
						(* k +map_dash_wide) +join_round +cap_butt +cap_butt))))
				(setq i (+ i +map_dash_apart))))
		(map-runs tunnels))
	(each (lambda ((i j))
			(defq hs (. circuit :find :hs) over (if (>= (elem-get hs i) (elem-get hs j)) i j))
			(road (map-line (- over +map_over) (+ over +map_over) 1)
				(if (> (elem-get bridges (% (+ over n) n)) +double_0) +map_bridge +map_edge)))
		(. circuit :find :crosses))
	;the start, a bar across the road
	(defq s (. circuit :find :start) hw (* (. circuit :find :width) +map_start_wide))
	(bind '(ax ay) (map-edge s hw))
	(bind '(bx by) (map-edge s (neg hw)))
	(.-> *map* (:set_color +map_start)
		(:fpoly 0.0 0.0 +winding_none_zero (list (path-stroke-polyline (path ax ay bx by) 1.2 +join_miter +cap_square +cap_square)))
		(:swap +swap_write))
	(marker-draw))

(defun map-place ()
	; (map-place)
	;the map's two canvases in the top right of the picture, in front of
	;it, (:add_front): a child added is put at the back, behind the rest.
	;A part of the picture's height: made again of that size when the
	;picture is another size, and the plan drawn again on it
	(bind '(w h) size)
	(defq px (/ h +map_part))
	(when (/= px map_px)
		(. *map* :sub) (. *marker* :sub)
		(setq *map* (map-canvas px) *marker* (map-canvas px) map_px px)
		(if circuit (map-draw)))
	(each (lambda (view)
			(. *backdrop* :add_front view)
			(. view :change (- w px +map_in) +map_in px px))
		(list *map* *marker*)))

;;;;;;;;;;;;;;;;
; the circuit
;;;;;;;;;;;;;;;;

(defun road-at (s)
	; (road-at s) -> (place way)
	;the middle of the road so far round, metres, and the way along it,
	;between its samples
	(bind '(xs zs hs txs tzs) (map (# (. circuit :find %0)) '(:xs :zs :hs :txs :tzs)))
	(defq n (. circuit :find :n) at (/ s (. circuit :find :step)) i (n2i (floor at)) f (- at (n2d i))
		i (% (+ (% i n) n) n) j (% (inc i) n) g (- +double_1 f))
	(list (doubles (+ (* g (elem-get xs i)) (* f (elem-get xs j))) (+ (* g (elem-get hs i)) (* f (elem-get hs j)))
			(+ (* g (elem-get zs i)) (* f (elem-get zs j))))
		(vector-norm (doubles (+ (* g (elem-get txs i)) (* f (elem-get txs j))) +double_0
			(+ (* g (elem-get tzs i)) (* f (elem-get tzs j)))))))

(defun chunks-forget ()
	; (chunks-forget)
	;every chunk let go of, the render's meshes with them; one a child is
	;making is for no one when it comes
	(. chunks :each (lambda (key (state mid & & & & & & trees))
		(when (eql state :mesh)
			(. render :unmesh mid)
			(if trees (. render :unmesh (inc mid))))))
	(setq chunks (Fmap 101) outs (Fmap 101) mesh_bytes 0))

;;;;;;;;;;;;;;;;
; the chunks
;;;;;;;;;;;;;;;;

(defun chunk-ask (key kind level x z)
	; (chunk-ask key kind level x z) -> job
	;a chunk known now, its job for the farm
	;two numbers, its own and its trees'
	(defq mid mesh_next)
	(setq mesh_next (+ mesh_next 2))
	(. outs :insert mid key)
	(. chunks :insert key (list :out mid kind level x z :nil 0 :nil))
	(setf-> (str-alloc +chunk_size)
		(+chunk_id mid) (+chunk_kind kind) (+chunk_level level) (+chunk_seed seed) (+chunk_x x) (+chunk_z z)))

(defun farm-new ()
	; (farm-new)
	;the farm of children on this machine's nodes, off this one, that make
	;a circuit's chunks, made the first time; after it the same farm, its
	;jobs dropped and its answers sent to a new mailbox, (:reply_to), so
	;nothing it was making for the last circuit comes in,
	;docs/ai_digest/render_farm.md. Its children keep what they have made
	;that is not of a circuit, each kind of tree's mesh and the kernel that
	;places them, and make the circuit of a new seed as it comes
	(cond
		(jobs
			(elem-set select +select_reply (mail-mbox))
			(. jobs :reply_to (elem-get select +select_reply)))
		((setq jobs (Jobs (cat *app_root* "child.lisp") (elem-get select +select_task)
			(elem-get select +select_reply) (list (max 1 (dec (length (lisp-nodes :t))))) :t)))))

(defun ride-start (c)
	; (ride-start c) -> double
	;where round a circuit the ride starts, +start_before short of its
	;start line, so the line is seen coming
	(defq round (. c :find :length) at (- (* (n2d (. c :find :start)) (. c :find :step)) +start_before))
	(if (< at +double_0) (+ at round) at))

(defun circuit-set (name)
	; (circuit-set name)
	;the circuit of a name, from its start; every chunk of the last let
	;go of, and its farm's jobs, its answers new, (farm-new), and the pieces
	;of the road asked for
	;the circuit it is on again only back to its start, all of it kept
	(cond
		((= (circuit-seed name) seed)
			(setq ride (ride-start circuit)))
		((defq c (circuit-make (circuit-seed name)))
		(setq circuit c seed (circuit-seed name) ride (ride-start c))
		(chunks-forget)
		(map-draw)
		(farm-new)
		;one the app names lit on its bar, any other none of it; the name's
		;field is the user's, never written by the app
		(. *circuits* :set_selected (ifn (find name (circuit-names)) -1))
		;kept, to start on it next time, drive.tre
		(scatter *config* :circuit name)
		(defq asks (list))
		(times (/ (+ (. c :find :n) (dec +road_piece)) +road_piece)
			(push asks (chunk-ask (cat "r" (str (!))) +chunk_road 0 (!) 0)))
		(. jobs :add asks))))

(defun land-size (level)
	(* +chunk_base (n2d (<< 1 level))))

(defun land-key (level cx cz)
	(cat (str level) " " (str cx) " " (str cz)))

(defun land-split? (level cx cz)
	; (land-split? level cx cz) -> :t | :nil
	;is a chunk near enough the eye to be drawn as its four finer ones: its
	;nearest edge across the land, so every place of its four is at least
	;as far, (land-morphs)
	(when (> level 0)
		(bind '(ex & ez) eye)
		(defq size (land-size level) x0 (* (n2d cx) size) z0 (* (n2d cz) size)
			dx (max +double_0 (- x0 ex) (- ex (+ x0 size))) dz (max +double_0 (- z0 ez) (- ez (+ z0 size))))
		(< (sqrt (+ (* dx dx) (* dz dz))) (* +split size))))

(defun land-morphs ()
	; (land-morphs) -> (doubles ...)
	;for each level, from how far across the land a chunk of it is brought
	;to the level up, and is all of it: of how near that one is split, so
	;by when it is drawn in their place they have its shape. The top level
	;never
	(map! (lambda ()
			(defq near (if (< (!) +root_level) (* +split (land-size (inc (!)))) +morph_never))
			(doubles (* +morph_from near) (* +morph_to near)))
		'() 0 +chunk_levels))

(defun land-made (level cx cz)
	; (land-made level cx cz) -> :nil | (key ...)
	;the chunks made already that draw a square whole: itself, else its
	;four, else theirs, two levels down at most; :nil if a part of it has
	;none. A square no longer near enough to split, passed by, has had its
	;finer ones drawn, and itself perhaps never made: they draw it till it
	;comes, with no hole meanwhile
	(defq out (list) todo (list (list level cx cz 0)) whole :t)
	(while (and whole (nempty? todo))
		(bind '(l x z d) (pop todo))
		(defq key (land-key l x z) known (. chunks :find key))
		(cond
			((and known (eql (first known) :mesh)) (push out key))
			((and (> l 0) (< d 2))
				(each (lambda ((a b)) (push todo (list (dec l) (+ (* 2 x) a) (+ (* 2 z) b) (inc d)))) +quads))
			((setq whole :nil))))
	(if whole out))

(defun land-cover (asks)
	; (land-cover asks) -> ((key ...) wanted)
	;the chunks that draw the land: down the tree from its roots, the
	;chunks near enough the eye split into their four finer ones; then up
	;it, finest first, what draws each chunk's square, its four if all of
	;them can, else itself if it has come, else what of it has. A leaf
	;that has not come is asked for, drawn meanwhile by finer ones made
	;already, (land-made), and a chunk that is split and can not be drawn
	;whole, from +cover_level up, to cover the gap meanwhile. And with
	;them, wanted, an Fmap of every chunk of the tree by its key, what it
	;draws each, for (chunks-trim) to keep
	(defq row (map (# (cat (list +root_level) %0)) +roots) rows (list row) splits (Fmap 101) covers (Fmap 101))
	(while (nempty? row)
		(defq next (list))
		(each (lambda ((level cx cz))
				(when (land-split? level cx cz)
					(. splits :insert (land-key level cx cz) :t)
					(each (lambda ((a b)) (push next (list (dec level) (+ (* 2 cx) a) (+ (* 2 cz) b)))) +quads)))
			row)
		(push rows (setq row next)))
	(reach (lambda (row)
			(each (lambda ((level cx cz))
					(defq key (land-key level cx cz) known (. chunks :find key) ready (and known (eql (first known) :mesh)))
					(. covers :insert key (cond
						((. splits :find key)
							(defq kids (map (lambda ((a b)) (. covers :find (land-key (dec level) (+ (* 2 cx) a) (+ (* 2 cz) b)))) +quads)
								keys (reduce (lambda (all (& ks)) (cat all ks)) kids (list)))
							(cond
								((every (const first) kids) (list :t keys))
								(ready (list :t (list key)))
								(:t (and (not known) (>= level +cover_level) (push asks (chunk-ask key +chunk_land level cx cz)))
									(list :nil keys))))
						(ready (list :t (list key)))
						(:t (unless known (push asks (chunk-ask key +chunk_land level cx cz)))
							(if (defq made (land-made level cx cz)) (list :t made) (list :nil (list)))))))
				row))
		rows)
	(list (reduce (lambda (all (level cx cz)) (cat all (second (. covers :find (land-key level cx cz))))) (first rows) (list))
		covers))

(defun job-far (job)
	; (job-far job) -> double
	;how soon a job is wanted, the less the sooner: the pieces of the road
	;before any land, as they are few and the land is asked for afresh as
	;the eye goes on; and of each, all those whose middle is ahead of the
	;eye, nearest first, before all those behind it
	(defq kind (getf job +chunk_kind) x (getf job +chunk_x))
	(defq at (if (= kind +chunk_road)
			(first (road-at (* (n2d (+ (* x +road_piece) (/ +road_piece 2)))
				(. circuit :find :step))))
			(defq size (land-size (getf job +chunk_level))
				at (doubles (* (+ (n2d x) +double_1/2) size) (second eye) (* (+ (n2d (getf job +chunk_z)) +double_1/2) size))))
		d (nums-sub at eye) far (sqrt (nums-dot d d)))
	(if (< (nums-dot d forward) +double_0) (setq far (+ far +behind)))
	(if (= kind +chunk_road) (- far +road_first) far))

(defun chunk-came (msg)
	; (chunk-came msg)
	;a chunk made: its box kept, its mesh given to the render, and its
	;trees', drawn from the next frame, unless it has been let go of
	;meanwhile
	(defq mid (getf msg +chunk_reply_id) data (slice msg +chunk_reply_data -1)
		at (+ 48 (getf msg +chunk_reply_mesh)))
	(when (defq key (. outs :find mid))
		(. outs :erase mid)
		(when (defq known (. chunks :find key))
			(. render :mesh mid (push (floats) (slice data 48 at))
				(first (if (= (elem-get known 2) +chunk_road) road_files land_files)))
			(when (> (length data) at)
				(. render :mesh (inc mid) (push (floats) (slice data at -1)) (first tree_files))
				(elem-set known 8 :t))
			(elem-set known 0 :mesh)
			(elem-set known 6 (push (doubles) (slice data 0 48)))
			(elem-set known 7 (defq bytes (- (length data) 48)))
			(setq mesh_bytes (+ mesh_bytes bytes)))))

(defun chunks-trim (drawn wanted)
	; (chunks-trim drawn wanted)
	;past +cache_most bytes of meshes, the land furthest from the eye that
	;the view does not want let go of, till it is under: not one drawn, nor
	;any of its tree, an Fmap of their keys, a cover too. One it wants and
	;let go of would be asked for again at once, over and over, the farm
	;never done and a hole where it is
	(while (> mesh_bytes +cache_most)
		(defq far +double_-1 furthest :nil)
		(. chunks :each (lambda (key (state & kind & & & box &ignore))
			(when (and (eql state :mesh) (= kind +chunk_land) (not (. wanted :find key)) (not (find key drawn)))
				(defq d (nums-sub (nums-scale (nums-add (slice box 0 3) (slice box 3 6)) +double_1/2) eye))
				(if (> (defq d2 (nums-dot d d)) far) (setq far d2 furthest key)))))
		(unless furthest (setq mesh_bytes 0))
		(when furthest
			(bind '(& mid & & & & & bytes trees) (. chunks :find furthest))
			(. render :unmesh mid)
			(if trees (. render :unmesh (inc mid)))
			(. chunks :erase furthest)
			(setq mesh_bytes (- mesh_bytes bytes)))))

;;;;;;;;;;;;;;;;
; the frame
;;;;;;;;;;;;;;;;

(defun day-now (seconds)
	; (day-now seconds)
	;the day as it is, so many seconds on from where it started, slowed; the
	;slider where it is, unless a hand has had it in the last second
	(defq at (+ (/ seconds +day_slow) day_start) at (- at (* +day_total (n2d (n2i (/ at +day_total))))))
	(setq day_at at)
	(and (> (- (pii-time) day_dragged) 1000000)
		(/= (get :value *day*) (defq v (n2i (/ (* at +day_steps) +day_total))))
		(def (. *day* :dirty) :value v))
	(bind '(s m l h a d sh n) (day-state at))
	(setq sun_at s moon_way m sun l haze h above a daylight d shine sh night n))

(defun ride-on (dt)
	; (ride-on dt)
	;the eye on round the circuit, over the middle of the road, looking at
	;the road ahead
	(if riding (setq ride (+ ride (* +ride_speed dt))))
	(bind '(at &ignore) (road-at ride))
	(bind '(ahead &ignore) (road-at (+ ride +look_ahead)))
	(setq eye (nums-add at (doubles +double_0 +eye_over +double_0))
		forward (vector-norm (nums-sub (nums-add ahead (doubles +double_0 +look_over +double_0)) eye))
		right (vector-norm (doubles (neg (third forward)) +double_0 (first forward)))
		up (apply (const doubles) (vector-cross-3d right forward))))

(defun draw-frame ()
	; (draw-frame)
	;the ride on, the chunks it wants asked for, and the frame: those of
	;them in view, and the sky behind them
	(defq now (pii-time) dt (min +double_1/10 (/ (n2d (- now moved)) +second)))
	(setq moved now)
	(ride-on dt)
	(defq seconds (/ (n2d (- now began)) +second))
	(day-now seconds)
	;the land's tree, its four roots
	(defq asks (list))
	(bind '(drawn wanted) (land-cover asks))
	(when (nempty? asks) (. jobs :add asks))
	(. jobs :order (const job-far))
	(chunks-trim drawn wanted)
	(defq spread_x (/ (* +spread_y (n2d (first size))) (n2d (second size)))
		look (cat right (const (doubles +double_0)) up (const (doubles +double_0))
			(nums-scale forward +double_-1) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_1)))
		;the frustum's edges are at the near plane, the spreads at 1
		edge_x (* spread_x +near) edge_y (* +spread_y +near)
		lens (mat4x4-frustum (neg edge_x) edge_x edge_y (neg edge_y) +near +far)
		view (mat4x4-mul lens (mat4x4-mul look (mat4x4-translate (neg (first eye)) (neg (second eye)) (neg (third eye)))))
		sides (view-sides forward right up spread_x +spread_y)
		vvals (list (list 'lens view) (list 'eye eye))
		;the land's, of each level, how far off it is brought to the level up
		land_vals (map (# (list (list 'lens view) (list 'eye eye) (list 'morph %0))) (land-morphs))
		;the headlights, below the eye, on through dusk as the light goes
		lit (list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'haze haze) (list 'eye eye)
			(list 'lamp (nums-sub eye (nums-scale up +lamp_under))) (list 'lamp_way forward) (list 'lamp_side right)
			(list 'lamp_up up) (list 'lamps (max +double_0 (min +double_1 (* (- night +lamps_from) +lamps_rise))))
			;the land's noise, for the woods far off
			(list 'land_shift (first (. circuit :find :land))))
		road_p (cat lit (list (list 'half (* (. circuit :find :width) +double_1/2))
			(list 'start (* (n2d (. circuit :find :start)) (. circuit :find :step))) (list 'round (. circuit :find :length))))
		draws (list))
	(defq trees (list))
	(each (lambda (key)
			(bind '(& mid & level & & box & has) (. chunks :find key))
			(when (view-box? sides eye (slice box 0 3) (slice box 3 6))
				(push draws (list mid (elem-get land_vals level) lit))
				(if has (push trees (list (inc mid) vvals lit '() tree_files)))))
		drawn)
	;the trees after the land, so the land hides those behind it first
	(setq draws (cat draws trees))
	(. chunks :each (lambda (key (state mid kind & & & box &ignore))
		(and (eql state :mesh) (= kind +chunk_road) (view-box? sides eye (slice box 0 3) (slice box 3 6))
			(push draws (list mid vvals road_p '() road_files)))))
	(def render :clear (argb haze))
	(if (= (% frames +map_every) 0) (marker-draw))
	(. render :frame (cat draws
		;the moon, the eye's way to it the same however far the eye goes, as
		;anything in the sky, turning slowly on its leaning axis
		(list (list +mesh_moon (list (list 'model (mat4x4-mul (mat4x4-translate
						(+ (first eye) (* (first moon_way) +moon_far)) (+ (second eye) (* (second moon_way) +moon_far))
						(+ (third eye) (* (third moon_way) +moon_far)))
					(mat4x4-mul (mat4x4-scale +moon_size +moon_size +moon_size) (defq spin (mat4x4-mul (mat4x4-rotz +moon_lean)
						(mat4x4-roty (* seconds +moon_turn)))))))
				(list 'spin spin) (list 'lens view))
			(list (list 'sun sun_at) (list 'haze haze) (list 'above above) (list 'rise (second moon_way))
				(list 'bright (+ +sky_bright (* +double_3 night))))
			(list moon_map) moon_files))
		(list (list +mesh_sky '()
			(list (list 'forward forward) (list 'right right) (list 'up up)
				(list 'spread (doubles spread_x +spread_y)) (list 'sun sun_at) (list 'haze haze) (list 'above above)
				(list 'moon moon_way) (list 'night night) (list 'time seconds) (list 'starry +double_1))
			'() sky_files))))
	(++ frames))

;;;;;;;;;;;;;;;;
; the window
;;;;;;;;;;;;;;;;

(defun set-size (wanted)
	; (set-size wanted)
	;the window the size of the frame wanted, now; the canvas of it is made
	;when the next frame is given, and the one there is shown the size
	;till then
	(bind '(w h) wanted)
	(def *backdrop* :min_width w :min_height h :want_width w :want_height h)
	(. *window* :fit)
	(. (ifn shown *canvas*) :change 0 0 w h)
	(. *window* :layout)
	(setq want wanted))

(defun new-canvas ()
	; (new-canvas)
	;a canvas of the size wanted, if that is not the size there is, drawn
	;on from this frame, put on show once a frame of it is whole
	(unless (eql want size)
		(unless shown (setq shown *canvas*))
		(setq *canvas* (make-canvas want) size want)
		(. render :canvas *canvas*)))

(defun show-canvas ()
	; (show-canvas)
	;a frame of the new canvas is whole: it goes on show, and the old one
	;is let go of; the map over it again
	(.-> shown :sub :free)
	(. *backdrop* :add_child *canvas*)
	(bind '(w h) size)
	(. *canvas* :change 0 0 w h)
	(map-place)
	(. *window* :layout)
	(setq shown :nil))

(defun bar-show ()
	; (bar-show)
	;the toolbar's row laid out again, a button's symbol and so its width
	;changed
	(.-> *window* :layout :dirty_all))

(defun ride-show ()
	;the ride's button a filled circle while it goes, to hold it, a circle
	;while it is held: not the music's play and pause
	(defq button (first (. *ride* :children)))
	(. button :set_text (num-to-utf8 (if riding +sym_filled_circle +sym_circle)))
	(def button :tip_text (if riding "hold the ride" "ride on"))
	(bar-show))

(defun music-show ()
	;the play button a pause while the music is on, to stop it, its tip the
	;song's name
	(defq play (second (. *music* :children)) song (. music :title))
	(. play :set_text (num-to-utf8 (if song +sym_media_pause +sym_media_play)))
	(def play :tip_text (ifn song "play"))
	(bar-show))

(defun config-default ()
	;the first time
	(scatter (Emap) :version +config_version :circuit (first (circuit-names)) :name "" :large :nil :music :t :day 60))

(defun config-load ()
	;the defaults with what was kept laid over them,
	;docs/ai_digest/app_configuration.md
	(setq *config* (config-default))
	(and (defq old (with-read-lock +config_file
				(tree-load (file-stream +config_file))))
		(<= (ifn (. old :find :version) 0) +config_version)
		(. old :each (lambda (key val)
			(unless (eql key :version) (. *config* :insert key val))))))

(defun config-save ()
	(scatter *config* :large (eql want +large) :music music_on :day (n2i day_at) :name (get :clear_text *name*))
	(with-write-lock +config_file
		(tree-save (file-stream +config_file +file_open_write) *config*)))

(defun next-frame ()
	;the next frame, if the last is whole; a new canvas goes on show once
	;a frame of it is whole
	(unless (. render :busy)
		(defq start (pii-time))
		(if shown (show-canvas))
		(new-canvas)
		(draw-frame)
		(setq given start frame_took (- (pii-time) start))))

(defun main ()
	(setq select (task-mboxes +select_size)
		render (Render-tris *canvas* (first land_files) (second land_files)))
	(. render :mesh +mesh_sky (sky-verts) (first sky_files))
	(. render :mesh +mesh_moon (globe-verts 48 24) (first moon_files))
	;the moon's map, its pixels in shared memory if the host has it, so the
	;nodes that draw a strip each all read the one copy of it
	(setq moon_map (. (shader-strip-picture (canvas-load "lib/gpu/data/moon.cpm" +load_flag_noswap)) :swap +swap_write))
	(config-load)
	(setq day_start (n2d (. *config* :find :day)))
	(if (. *config* :find :large) (set-size +large))
	(setq music (Music select +select_music) music_on (. *config* :find :music))
	(if music_on (. music :start))
	(music-show)
	(ride-show)
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	(def *window* :tip_mbox (elem-get select +select_tip))
	(map-place)
	(. *window* :open)
	;the circuit it was on, and what the user had in the name's field back
	;in it, the one time the app puts anything there
	(circuit-set (. *config* :find :circuit))
	(. *name* :set_text (ifn (. *config* :find :name) ""))
	(unless circuit (circuit-set (first (circuit-names))))
	(setq due (+ (pii-time) +timer_rate))
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;a frame that was out is whole: the next at once if it took a
				;tick or more, else the timer gives it
				(and (not (. render :busy)) (>= (- (pii-time) given) (max +timer_rate (* frame_took 4)))
					(next-frame)))
			((. music :mail idx msg))
			((= idx +select_task) (. jobs :launched msg))
			((= idx +select_reply)
				(when (. jobs :answered msg) (chunk-came msg)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_max) (set-size +large))
					((= id +event_min) (set-size +small))
					((= id +event_circuit)
						(circuit-set (elem-get (circuit-names) (. *circuits* :get_selected))))
					((= id +event_name)
						(defq name (get :clear_text *name*))
						(if (nempty? (circuit-key name)) (circuit-set name)))
					((= id +event_prev) (. music :move -1))
					((= id +event_next) (. music :move 1))
					((= id +event_day)
						(setq day_dragged (pii-time)
							day_start (- (/ (* (n2d (get :value *day*)) +day_total) +day_steps)
								(/ (n2d (- (pii-time) began)) (* +second +day_slow)))))
					((= id +event_ride)
						(setq riding (not riding))
						(ride-show))
					((= id +event_music)
						(setq music_on (not (. music :title)))
						(if music_on (. music :start) (. music :stop))
						(music-show))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick, if the last is not still out
				(defq start (pii-time))
				(next-frame)
				(defq took (- (pii-time) start))
				(setq due (max (+ due (max +timer_rate (* took 4))) (pii-time)))
				(mail-timeout (elem-get select +select_timer) (max 1 (- due (pii-time))) 0)
				(. render :tick)
				(when (>= (- (defq now (pii-time)) since) 1000000)
					(defq rate (/ (* frames 1000000) (- now since)) out 0)
					(. chunks :each (lambda (key (state &ignore)) (if (eql state :out) (++ out))))
					(. *status* :set_text (cat (str rate) " fps, " (str (/ (defq metres (n2i (. circuit :find :length))) 1000))
							"." (str (/ (% metres 1000) 100)) " km" (if (> out 0) (cat ", making " (str out)) "")))
					(music-show)
					(setq frames 0 since now)
					(. jobs :refresh 20000000)))))
	(config-save)
	(. music :stop)
	(setq jobs (jobs-end jobs select +select_task +select_reply))
	(. render :close)
	(. *window* :close))
