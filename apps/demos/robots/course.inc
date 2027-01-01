;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a course of Robots: pieces laid on the squares of a grid, one after another,
; made of a name and a grade, so the same for anyone given both. Every piece
; fills a square, and is flat where it begins and ends, so any may follow
; any. Each is a record of its own with a state, so one may come to be held
; by a side, or to change, and the rest of the course be as it was.
;
; A course goes along z, and turns across to either side and back again at a
; corner, a piece with nothing on it. It never goes back along z, nor turns at
; two pieces running, so it is never beside itself, and no way is shorter than
; the course.
;
; A square is so many levels up, the ground solid under it, and a climb is a
; piece that ends a level over where it began, or under. The rest end where
; they began, whatever hills and pits are in them.
;
; A piece is made of boxes, (piece-boxes), and nothing else: what is drawn of
; it is their faces, (box-verts), and what a robot is to stand on are the
; same boxes, so the two can not disagree.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")
(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/matrix.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/random.inc")
(import "lib/collections/fmap.inc")
(import "lib/gpu/lights.inc")
(import "./rows.inc")
(import "./marks.inc")

;a piece: what kind it is, what its own numbers are made of, how hard it is,
;0 to 1, which side holds it, 0 none, what is on it, a +state, its
;square, along x and along z, the way it is come onto, a +way, how many
;levels up that is, and how many more it is left at, 1, 0 or -1
(enums +piece 0
	(enum kind seed hard held state east north way level rise))
;what is on a piece: nothing, or a charge pack
(enums +state 0
	(enum none pack))

;the ways over the grid, a quarter turn each from z round to x, but back
(enums +way 0
	(enum north east back west))

;the kinds, the gate at each end, a corner and a climb, that come as they
;may, and then the easiest first, a grade having so many of them; and past those of
;a course, that a battle ground alone has, ./arena.inc, a base and what is to hide behind
(enums +kind 0
	(enum gate corner climb flat ramp hills rubble pit stairs gap hurdles beam tunnel)
	(enum base block))
;a side's place in what holds a piece, +piece_held, 0 none
(defq +held_from 1)

;a box: its middle, half its sizes, how far it is turned about x, up along
;z for more, and what it is made of
(enums +box 0
	(enum at half pitch skin))

;how wide a square is and half of that, metres, how thick its deck, how far
;under level 0 the ground is, how high a level is and how many there are, and how many grades there are, and pieces between
;the gates at grade 0 and more for each grade, and how many numbers a
;corner of a mesh is, (box-verts)
(defq +corner_size 12 +piece_long (n2d +piece_metres) +piece_half (/ +piece_long 2d) +deck_thick 0.3d +ground_down 1.5d
	+level_high 1.2d +levels 4
	+grades 8 +course_least 8 +course_more 3
	;how far each +way goes along x and z
	+way_steps ''((0 1) (1 0) (0 -1) (-1 0))
	;how high a lamp is on its post, and its colour, of a course and a battle ground
	+post_high 4.2d +post_tone (doubles 8d 5.4d 2.8d))

(defq ;the ground under the course, for what falls past it
	+ground_box `',(list (doubles 0d (- -0.5d +ground_down) 0d) (doubles 900d 0.5d 900d) :nil))

;module
(env-push)

;how many kinds past the climb there are at grade 0, one more for each grade;
;how likely a corner is once there has been a piece since the last, and a
;climb where there is no corner, and how many steps one of steps has;
;how much of how hard a piece is comes of its grade, the rest by chance;
;how many boulders there are across a piece of rubble and along it, how far apart
;across, and how far to the side the clear way through them goes; how many steps
;a stair has; how many slopes the hills
;are made of, and how many hills; how far in the sides of a slope are of
;the floor's, so no two faces are in one place
(defq +kinds_least 6 +blocks_many 3 +corner_odds 0.35d +climb_odds 0.35d +climb_steps 8 +hard_grade 0.75d +rubble_across 9 +rubble_along 9 +rubble_apart 0.85d +rubble_bend 1.5d +stairs_many 4
	+hills_slopes 16 +hills_many 2d +inset 0.02d
	;the lamps: how far out from the side of a square a post stands, how far in
	;over it its lamp is, how far apart they are at least, squares, and how far
	;one lights, metres; and a gate's, how high, and its colour
	+lamp_out 0.3d +lamp_arm 0.95d +lamps_apart 2 +lamp_reach 13d +lamp_gate 2.85d +lamp_gate_side 1.6d
	+lamp_gate_tone (doubles 1.3d 1.7d 2.1d)
	;the charge packs: how many squares from one to the next, how high over the
	;floor one is, and on a square that is not flat all over how far in, where every
	;square is, and to which side
	+packs_apart 3 +pack_high 0.5d +pack_in 0.45d +pack_side 1.6d
	;a bridge: half how wide the way under it is, how thick it is, where its ramps
	;begin, clear of the feet of one that is put down before them, and where they are at its top; and the room over a piece with none
	+bridge_in 1.45d +bridge_thick 0.1d +bridge_foot 0.9d +bridge_top 3.8d +head_open 100d
	+box_axes 3 +corner_ways ''((-1 -1) (1 -1) (1 1) (-1 1)) +corners_out ''(0 1 2 0 2 3) +corners_in ''(0 2 1 0 3 2))

(defun course-plan (name grade)
	; (course-plan name grade) -> (piece ...)
	;the pieces of a course in order, a gate first and last, no kind next to
	;its like, and what comes before the last is no corner
	(defq state (rnd-name-seed (cat name " " (str grade))) out (list) was +kind_gate way +way_north east 0 north 0 rise 0
		many (+ +course_least (* grade +course_more)) kinds (min (- +kind_base +kind_flat) (+ +kinds_least grade))
		pick (lambda () (bind '(r s) (rnd-next state)) (setq state s) r) level (n2i (* (pick) (const (n2d +levels))))
		piece (lambda (kind) (list kind (n2i (* (pick) 1000000d))
			(+ (* +hard_grade (/ (n2d grade) (const (n2d (dec +grades))))) (* (- 1d +hard_grade) (pick))) 0
			(if (and (/= kind +kind_gate) (= (% (length out) +packs_apart) (dec +packs_apart))) +state_pack +state_none) east north way level rise))
		;on to the next square, the way it is going
		on (lambda () (bind '(x z) (elem-get +way_steps way)) (setq east (+ east x) north (+ north z))))
	(push out (piece +kind_gate))
	(times many
		(on)
		(defq kind was)
		(cond
			((and (> (length out) 1) (< (length out) many) (/= was +kind_corner) (< (pick) +corner_odds))
				(push out (piece (setq was +kind_corner)))
				(setq way (if (= way +way_north) (if (< (pick) 0.5d) +way_east +way_west) +way_north)))
			((and (/= was +kind_climb) (< (pick) +climb_odds))
				;down from the top, up from the bottom, else either
				(setq rise (cond ((= level 0) 1) ((= level (dec +levels)) -1) ((< (pick) 0.5d) 1) (-1)))
				(push out (piece (setq was +kind_climb)))
				(setq level (+ level rise) rise 0))
			(:t (while (= kind was) (setq kind (+ +kind_flat (n2i (* (pick) (n2d kinds))))))
				(push out (piece (setq was kind))))))
	(on)
	(push out (piece +kind_gate)))

(defun way-back (way)
	; (way-back way) -> way
	;the other way round
	(% (+ way 2) +way_size))

(defun piece-turned (piece to_way)
	; (piece-turned piece to_way) -> piece
	;a piece as it is to one that goes over it that way: from its far end what
	;went up goes down, and what bent to the left bends to the right, by its seed
	(enum-bind +piece piece kind seed hard held state east north way level rise)
	(if (= to_way (way-back way)) (list kind (inc seed) hard held state east north to_way (+ level rise) (neg rise))
		(list kind seed hard held state east north to_way level rise)))

(defun course-turned (pieces)
	; (course-turned pieces) -> (piece ...)
	;a course as it is to one that goes over it from its end to its start: into each
	;piece the way that it was left by
	(defq way (elem-get (last pieces) +piece_way))
	(rmap (lambda (piece)
			(defq to_way (way-back way))
			(setq way (elem-get piece +piece_way))
			(piece-turned piece to_way)) pieces))

(defun course-long (pieces)
	; (course-long pieces) -> double
	;how far it is from its start to its end, along the middle of it
	(* +piece_long (n2d (length pieces))))

(defun piece-middle (piece)
	; (piece-middle piece) -> doubles
	;how high it is there is between where it is come onto and left
	(enum-bind +piece piece kind seed hard held state east north way level rise)
	(doubles (* +piece_long (n2d east)) (* +level_high (+ (n2d level) (* 0.5d (n2d rise)))) (* +piece_long (n2d north))))

(defun piece-model (piece)
	; (piece-model piece) -> mat4x4
	;where a piece is and how it is turned: (piece-boxes) has it come onto
	;along z at 0, its floor there at 0
	(bind '(x & z) (piece-middle piece))
	(mat4x4-mul (mat4x4-translate x (* +level_high (n2d (elem-get piece +piece_level))) z) (mat4x4-mul (mat4x4-roty (* (const (/ +double_pi 2d)) (n2d (elem-get piece +piece_way))))
		(const (mat4x4-translate 0d 0d (neg +piece_half))))))

(defun piece-pack (piece)
	; (piece-pack piece) -> :nil | doubles
	;where the charge pack of a piece is, if it has one: over the middle of a flat, and
	;of any other just past where it is come onto, to the one side or the other by its
	;seed, so it is to be steered for, but in the middle before a beam, that is gone
	;onto there
	(when (= (elem-get piece +piece_state) +state_pack)
		(defq kind (elem-get piece +piece_kind) flat (or (= kind +kind_flat) (= kind +kind_corner)))
		(slice (mat4x4-vec4-mul (piece-model piece) (doubles (cond ((or flat (= kind +kind_beam)) 0d) ((even? (elem-get piece +piece_seed)) +pack_side) ((neg +pack_side)))
			+pack_high (if flat +piece_half +pack_in) 1d)) 0 3)))

(defun hard-of (piece from more)
	; (hard-of piece from more) -> double
	;a size of a piece, so much and so much more the harder it is
	(+ (n2d from) (* (elem-get piece +piece_hard) (n2d more))))

(defun piece-bend (piece)
	; (piece-bend piece) -> double
	;how far to the side its middle goes, there and back, the clear way through
	;rubble: to the one side or the other by its seed
	(cond
		((/= (elem-get piece +piece_kind) +kind_rubble) 0d)
		((even? (elem-get piece +piece_seed)) +rubble_bend)
		((neg +rubble_bend))))

(defun piece-head (piece)
	; (piece-head piece) -> double
	;how much room there is over the floor down its middle, under a bridge the less
	;the harder. What has not enough goes over that, by a ramp at each side of it
	(if (= (elem-get piece +piece_kind) +kind_tunnel) (hard-of piece 1.2 -0.35) +head_open))

(defun bend-at (bend off)
	; (bend-at bend off) -> double
	;how far to the side a piece's middle is, so far from the middle of its length
	(defq c (cos (* off (const (/ +double_pi +piece_long)))))
	(* bend c c))

(defun course-at (pieces far)
	; (course-at pieces far) -> doubles
	;the place so far along the middle of a course: into a square to its
	;middle, and out of it the way of the next, and round by a clear way that bends
	(defq far (max 0d (min far (- (course-long pieces) 0.001d))) i (n2i (/ far +piece_long)) off (- far (* (n2d i) +piece_long) +piece_half)
		piece (elem-get pieces i) next (if (> off 0d) (ifn (if (< (inc i) (length pieces)) (elem-get pieces (inc i))) piece) piece))
	(bind '(x z) (map (const n2d) (elem-get +way_steps (elem-get next +piece_way))))
	(defq side (bend-at (piece-bend piece) off))
	(nums-add (piece-middle piece) (doubles (+ (* off x) (* side z))
			(* (/ off +piece_long) +level_high (n2d (elem-get piece +piece_rise))) (- (* off z) (* side x)))))

(defun box-between (x0 x1 y0 y1 z0 z1 skin)
	; (box-between x0 x1 y0 y1 z0 z1 skin) -> box
	;one that is not turned, from side to side
	(defq mid (# (* 0.5d (+ %0 %1))) half (# (* 0.5d (- %1 %0))))
	(list (doubles (mid x0 x1) (mid y0 y1) (mid z0 z1)) (doubles (half x0 x1) (half y0 y1) (half z0 z1)) 0d skin))

(defun box-slope (wide z0 y0 z1 y1 thick skin)
	; (box-slope wide z0 y0 z1 y1 thick skin) -> box
	;one half so wide whose top goes from one height to another along z
	(defq dy (- y1 y0) dz (- z1 z0) long (sqrt (+ (* dy dy) (* dz dz))) under (/ (* thick 0.5d) long))
	(list (doubles 0d (- (* 0.5d (+ y0 y1)) (* dz under)) (+ (* 0.5d (+ z0 z1)) (* dy under)))
		(doubles wide (* thick 0.5d) (* long 0.5d)) (atan2 dy dz) skin))

(defun land (down z0 z1 &optional top skin x0 x1)
	; (land down z0 z1 [top skin x0 x1]) -> (box box)
	;floor and the solid ground under it, to down, its top at 0 or top, all
	;the way across, or from x0 to x1. The one is as wide as the other: a foot
	;that is off the side of it has no lip to be caught under
	(setd top 0d skin +skin_deck x0 (neg +piece_half) x1 +piece_half)
	(defq under (- top +deck_thick))
	(list (box-between x0 x1 under top z0 z1 skin)
		(box-between x0 x1 down under z0 z1 +skin_earth)))

(defun box-aside (box x)
	; (box-aside box x) -> box
	;the same so far to the side
	(elem-set box +box_at (nums-add (elem-get box +box_at) (doubles x 0d 0d))))

(defun rubble (seed high room bend)
	; (rubble seed high room bend) -> (box ...)
	;boulders all over a piece, a row across at a time, small ones, then bigger up
	;to high at its middle, then small again, each lying as the pile does there, so
	;they may be climbed, but none within room of its clear way
	(defq out (list) long (/ (const (- +piece_long 1.6d)) (const (n2d +rubble_along)))
		pile (# (* high (sin (* (const (/ +double_pi (n2d +rubble_along))) (n2d %0))))) aside (# (bend-at bend (- %0 +piece_half))))
	(times +rubble_along
		(defq row (!) z0 (+ (* long (n2d row)) 0.8d) z1 (+ z0 long) ways (list (aside z0) (aside (* 0.5d (+ z0 z1))) (aside z1)))
		(times +rubble_across
			(bind '(a b c d) (rnd-picks (rnd-hash seed (+ (* row +rubble_across) (!)) 1) 4))
			(defq wide (+ 0.36d (* a 0.12d)) lie (# (* (pile %0) (+ 0.75d (* %1 0.5d))))
				x (+ (* +rubble_apart (n2d (- (!) (const (/ +rubble_across 2))))) (* (- d 0.5d) 0.06d)))
			(if (every (# (> (- (abs (- x %0)) wide) room)) ways)
				(push out (box-aside (box-slope wide (- z0 +inset) (lie row b) (+ z1 +inset) (lie (inc row) c) (+ high 0.2d) +skin_stone) x)))))
	out)

(defun bank (wide z0 y0 z1 y1 skin &optional least)
	; (bank wide z0 y0 z1 y1 skin [least]) -> box
	;a slope with no gap under it, down to the lower of its two ends, but nothing of
	;it lower than least
	(defq dy (- y1 y0) dz (- z1 z0) deep (abs dy))
	(if least (setq deep (min deep (- (min y0 y1) least))))
	(box-slope (- wide +inset) z0 y0 z1 y1 (/ (* deep (sqrt (+ (* dy dy) (* dz dz)))) dz) skin))

(defun piece-boxes (piece)
	; (piece-boxes piece) -> (box ...)
	;what a piece is made of, where it starts at z 0
	(enum-bind +piece piece kind seed hard held state east north way level rise)
	(defq wide +piece_half long +piece_long mid (* long 0.5d) down (neg (+ +ground_down (* +level_high (n2d level)))) floor_all (land down 0d long)
		more (# (hard-of piece %0 %1)))
	(case kind
		(+kind_gate
			(defq high 3d post 0.15d out (- wide post post))
			(cat floor_all (list
				(box-between (neg wide) (neg out) 0d high (- mid post) (+ mid post) +skin_steel)
				(box-between out wide 0d high (- mid post) (+ mid post) +skin_steel)
				(box-between (neg wide) wide high (+ high 0.5d) (- mid post) (+ mid post) +skin_stripe))
				;its floodlights, under it
				(map (# (box-between (- %0 0.5d) (+ %0 0.5d) (- high 0.1d) (+ high 0.1d) (- mid post 0.1d) (+ mid post 0.1d) +skin_glow))
					(list (neg +lamp_gate_side) +lamp_gate_side))))
		(+kind_climb
			;a slope or steps, by its seed, from the lower side to the higher,
			;the harder the shorter
			(defq run (more 6.0 -2.5) z0 (* 0.5d (- long run)) z1 (- long z0)
				high (* +level_high (n2d rise)) low (min 0d high) top (max 0d high))
			(cat (land down 0d z0) (land down z1 long high) (land down z0 z1 low)
				(if (even? seed) (list (bank wide z0 0d z1 high +skin_steel))
					(map! (lambda ()
							(defq tread (/ run (const (n2d +climb_steps))) in (* (n2d (!)) tread) y (* +level_high (/ (n2d (!)) (const (n2d +climb_steps))))
								side (- wide +inset))
							(box-between (neg side) side (+ low y) (+ low y (const (/ +level_high (n2d +climb_steps))))
								(if (> rise 0) (+ z0 in) z0) (if (> rise 0) z1 (- z1 in)) (if (even? (!)) +skin_stone +skin_steel)))
						'() 0 +climb_steps))))
		(+kind_ramp
			(defq high (more 0.4 0.9) z0 0.5d z1 3d)
			(cat floor_all (list
				(bank wide z0 0d z1 high +skin_steel)
				(box-between (neg wide) wide 0d high z1 (- long z1) +skin_deck)
				(bank wide (- long z1) high (- long z0) 0d +skin_steel))))
		(+kind_hills
			;as a wave goes, from its foot to its foot
			(defq high (more 0.3 0.6) edge 0.5d step (/ (- long 1d) (const (n2d +hills_slopes)))
				at (# (* high 0.5d (- 1d (cos (* (const (/ (* +double_2pi +hills_many) (n2d +hills_slopes))) (n2d %0)))))))
			(cat floor_all (map! (lambda ()
					(defq z (+ edge (* step (n2d (!)))))
					(box-slope (- wide +inset) z (at (!)) (+ z step) (at (inc (!))) +deck_thick +skin_deck))
				'() 0 +hills_slopes)
				;solid under the slopes, as high as the lower end of each
				(map! (lambda ()
						(defq z (+ edge (* step (n2d (!)))) under (min (at (!)) (at (inc (!)))) in (* 2d +inset))
						(box-between (- in wide) (- wide in) (neg +inset) (max 0d (- under +inset)) z (+ z step) +skin_earth))
					'() 0 +hills_slopes)))
		(+kind_pit
			;a way round it at each side, the harder the narrower
			(defq deep (more 0.4 0.5) rim (more 1.1 -0.7) in (- wide rim) z0 0.8d z1 (more 3.0 -0.9))
			(cat (land down 0d z0) (land down (- long z0) long)
				(land down z0 (- long z0) 0d +skin_deck (neg wide) (neg in)) (land down z0 (- long z0) 0d +skin_deck in wide)
				(land down z0 (- long z0) (neg deep) +skin_earth (neg in) in)
				(list (bank in z0 0d z1 (neg deep) +skin_steel (neg +ground_down)) (bank in (- long z1) (neg deep) (- long z0) 0d +skin_steel (neg +ground_down)))))
		(+kind_rubble
			;over them, or by a clear way that is not straight, the harder the
			;higher they are and the narrower that is
			(cat floor_all (rubble seed (more 0.22 0.28) (more 0.8 -0.12) (piece-bend piece))))
		(+kind_stairs
			(defq rise (more 0.1 0.09) tread (more 0.55 -0.12))
			(cat floor_all (map! (lambda ()
					(defq in (+ 1d (* (n2d (!)) tread)) y (* (n2d (!)) rise))
					(box-between (neg wide) wide y (+ y rise) in (- long in) (if (even? (!)) +skin_stone +skin_steel)))
				'() 0 +stairs_many)))
		(+kind_gap
			;the widest is as far as a long step, no one can leap it
			(defq half (more 0.12 0.14) edge 0.2d)
			(cat (land down 0d (- mid half edge)) (land down (- mid half edge) (- mid half) 0d +skin_stripe)
				(land down (+ mid half) (+ mid half edge) 0d +skin_stripe) (land down (+ mid half edge) long)))
		(+kind_hurdles
			;the highest is as high as the highest stair
			(defq high (more 0.1 0.09) thin 0.06d)
			(cat floor_all (map (# (box-between (neg wide) wide 0d high (- %0 thin) (+ %0 thin) +skin_stripe))
				(list 2d mid (- long 2d)))))
		(+kind_beam
			;the narrowest is a little wider than the widest of the crew stands. It
			;is a wall and not a plank, for a foot off it is not to be caught under it
			(defq end 1.2d in (more 0.75 -0.2))
			(cat (land down 0d end) (land down end (- long end) 0d +skin_steel (neg in) in) (land down (- long end) long)))
		(+kind_tunnel
			;a bridge: under it down the middle, or up a ramp at either side, over
			;and down again, for those too tall
			(defq high (piece-head piece) top (+ high +bridge_thick) out (* 0.5d (- wide +bridge_in)) mid_x (- wide out) far_top (- long +bridge_top))
			(cat floor_all (list (box-between (neg +bridge_in) +bridge_in high top +bridge_top far_top +skin_stripe))
				(apply (const cat) (map (lambda (side)
						(defq x (* side mid_x))
						(list (box-between (- x out) (+ x out) 0d top +bridge_top far_top +skin_stone)
							(box-aside (bank out +bridge_foot 0d +bridge_top top +skin_steel) x)
							(box-aside (bank out far_top top (- long +bridge_foot) 0d +skin_steel) x)))
					(list -1d 1d)))))
		(+kind_base
			;a wall behind, a pad in its middle for what it keeps, and the line
			;its side sets out from, in that side's colour, all let into its floor
			(defq skin (+ +skin_ours (max 0 (- held +held_from))) pad 0.7d in (- mid pad) out (+ mid pad) line 6.7d end 6.95d)
			(cat (land down 0d in) (land down in out 0d +skin_deck (neg wide) (neg pad)) (land down in out 0d skin (neg pad) pad) (land down in out 0d +skin_deck pad wide)
				(land down out line) (land down line end 0d skin) (land down end long)
				(list (box-between (neg wide) wide 0d 0.9d 0d 0.2d skin))))
		(+kind_block
			;what is to hide behind, by its seed: a hall, two walls side on, or crates,
			;the harder the higher
			(defq high (more 1.7 0.9) in 0.7d)
			(cat floor_all (case (% seed +blocks_many)
				(0 (list (box-between (- in wide) (- wide in) 0d high in (- long in) +skin_stone)
					(box-between (- 1d wide) (- wide 1d) high (+ high 0.25d) 1d (- long 1d) +skin_steel)))
				(1 (cat (map (# (box-between (- %0 0.5d) (+ %0 0.5d) 0d high in (- long in) +skin_steel)) (list (- 1d wide) (- wide 1d)))
					(list (box-between (neg 3d) 3d 0d (* high 0.6d) (- mid 0.5d) (+ mid 0.5d) +skin_stripe))))
				(:t (map (lambda ((x z half tall)) (bind '(x z half) (map (const n2d) (list x z half)))
						(box-between (- x half) (+ x half) 0d (* high (n2d tall)) (- z half) (+ z half) (if (even? (!)) +skin_steel +skin_stripe)))
					'((-2.0 2.2 1.1 1.0) (1.9 2.6 0.9 0.6) (0.0 4.0 0.8 1.2) (2.0 5.8 1.1 1.0) (-1.9 5.4 0.9 0.6)))))))
		(:t floor_all)))

(defun course-lamps (pieces)
	; (course-lamps pieces) -> ((lamp post) ...)
	;what lights a course by night, each a lamp of lib/gpu/lights.inc, and
	;where its post is, (foot high turn), :nil a gate's, that has none: two
	;under each gate, and one on a post from the ground at the side of a
	;square, by turns the one side and the other, some squares from the last,
	;and at every corner, on the outside of it
	(defq out (list) since 0 side 1d)
	(each (lambda (piece next)
			(enum-bind +piece piece kind seed hard held state east north way level rise)
			(defq model (piece-model piece) turn (* (const (/ +double_pi 2d)) (n2d way))
				at (lambda (x y) (slice (mat4x4-vec4-mul model (doubles x y +piece_half 1d)) 0 3)))
			(++ since)
			(cond
				((= kind +kind_gate)
					(setq since 0)
					(each (# (push out (list (list (at %0 +lamp_gate) +lamp_reach +lamp_gate_tone) :nil))) (list (neg +lamp_gate_side) +lamp_gate_side)))
				((or (= kind +kind_corner) (>= since +lamps_apart))
					(when (= kind +kind_corner)
						(bind '(x z) (elem-get +way_steps (elem-get next +piece_way)))
						(bind '(ax & az) (nums-sub (at 1d 0d) (at 0d 0d)))
						(setq side (if (> (+ (* ax (n2d x)) (* az (n2d z))) 0d) -1d 1d)))
					(defq down (neg (+ +ground_down (* +level_high (n2d level)))) top (+ +post_high (* +level_high (n2d (max 0 rise)))) edge (* side (+ +piece_half +lamp_out)))
					(push out (list (list (at (* side (- (+ +piece_half +lamp_out) +lamp_arm)) (- top 0.25d)) +lamp_reach +post_tone)
							;it reaches the way of its x, in over the floor
							(list (at edge down) (- top down) (if (> side 0d) (+ turn +double_pi) turn))))
					(setq since 0 side (neg side)))))
		pieces (cat (rest pieces) (list (last pieces))))
	out)

(defun pack-boxes ()
	; (pack-boxes) -> (box ...)
	;a charge pack, a cross each way about its middle
	(map! (# (defq half (cat (const (doubles 0.08d 0.08d 0.08d)))) (elem-set half (!) 0.24d) (list (const (doubles 0d 0d 0d)) half 0d +skin_charge)) '() 0 3))

(defun post-boxes ()
	; (post-boxes) -> ((box ...) (box ...))
	;a lamp's post, a metre of it, up from its foot, and what is on the top
	;of it: an arm along x, and the lamp under the end of that
	(defq box (lambda (x0 x1 y0 y1 z skin) (box-between (n2d x0) (n2d x1) (n2d y0) (n2d y1) (n2d (neg z)) (n2d z) skin)))
	(list (list (box -0.06 0.06 0.0 1.0 0.06 +skin_pole))
		(list (box -0.09 1.0 -0.04 0.04 0.045 +skin_pole) (box 0.64 1.26 -0.09 -0.04 0.14 +skin_pole) (box 0.6 1.3 -0.19 -0.09 0.19 +skin_glow))))

(defun course-around (pieces)
	; (course-around pieces) -> ((x z) ...)
	;the middles of the squares of the ground under a course and next to it
	(defq seen (Fmap 101) out (list))
	(each (lambda (piece)
			(each (lambda (dx) (each (lambda (dz)
					(defq x (+ (elem-get piece +piece_east) dx) z (+ (elem-get piece +piece_north) dz) key (+ (* x 1000) z))
					(unless (. seen :find key)
						(. seen :insert key :t)
						(push out (list (* +piece_long (n2d x)) (* +piece_long (n2d z))))))
				'(-1 0 1))) '(-1 0 1)))
		pieces)
	out)

(defun course-solids (pieces)
	; (course-solids pieces) -> ((at half turn) ...)
	;what there is to stand on, lib/physics/jointed.inc's, every box of every
	;piece where it is in the course
	(apply (const cat) (map (lambda (piece)
			(bind '(x & z) (piece-middle piece))
			(defq y (* +level_high (n2d (elem-get piece +piece_level)))
				round (quat-axis-angle (const (doubles 0d 1d 0d)) (* (const (/ +double_pi 2d)) (n2d (elem-get piece +piece_way)))))
			(map (lambda ((at half pitch &ignore))
					(list (nums-add (doubles x y z) (quat-vec3-rot round (nums-sub at (const (doubles 0d 0d +piece_half))))) half
						;a box's pitch is up along z, a turn about x is down
						(if (= pitch 0d) round (quat-mul round (quat-axis-angle (const (doubles 1d 0d 0d)) (neg pitch))))))
				(piece-boxes piece))) pieces)))

(defun box-verts (out box)
	; (box-verts out box) -> out
	;the faces of a box, each two triangles that go round counter clockwise
	;seen from outside, put on the end of a doubles: of each corner where it
	;is, the way out, what it is made of, where on its face it is, metres
	;from the middle of that, and the way the first of those two goes
	(enum-bind +box box at half pitch skin)
	(defq c (cos pitch) s (sin pitch) made (n2d skin)
		axes (list (doubles 1d 0d 0d) (doubles 0d c (neg s)) (doubles 0d s c)))
	(each! (lambda (way)
			(defq i (!) a (% (inc i) +box_axes) b (% (+ i 2) +box_axes) across (elem-get axes a) along (elem-get axes b)
				half_a (elem-get half a) half_b (elem-get half b))
			(each (lambda (side)
					(defq face (nums-scale way side) mid (nums-add at (nums-scale face (elem-get half i))))
					(each (lambda (corner)
							(bind '(u v) (elem-get +corner_ways corner))
							(defq u (* (n2d u) half_a) v (* (n2d v) half_b) p (nums-add mid (nums-add (nums-scale across u) (nums-scale along v))))
							(push out (first p) (second p) (third p) (first face) (second face) (third face) made u v
								(first across) (second across) (third across)))
						(if (> side 0d) +corners_out +corners_in)))
				(list 1d -1d)))
		(list axes) 0 +box_axes)
	out)

(defun boxes-verts (boxes)
	; (boxes-verts boxes) -> doubles
	;all their faces, twelve numbers a corner, robot_vertex.shader's
	(reduce (const box-verts) boxes (doubles)))

(defun boxes-row (at high turn lamps)
	; (boxes-row at high turn lamps) -> doubles
	;an instance of a mesh of boxes, robot_vertex.shader's: where it is, how many times
	;as high it is made, how far round it is turned, and its lamps, (lamps-row)
	(defq way (quat-axis-angle (const (doubles 0d 1d 0d)) turn))
	(cat at (doubles high (second way) (third way) (last way) (first way)) lamps))

(defun piece-row (piece lamps)
	; (piece-row piece lamps) -> doubles
	;a piece's own, where (piece-model) has it
	(defq model (piece-model piece))
	(boxes-row (slice (mat4x4-vec4-mul model (const (doubles 0d 0d 0d 1d))) 0 -2) 1d
		(* (const (/ +double_pi 2d)) (n2d (elem-get piece +piece_way))) (lamps-row lamps (piece-middle piece))))

(defun boxes-mesh (boxes)
	; (boxes-mesh boxes) -> floats
	;the same as a render's (:mesh) takes them
	(nums-convert (boxes-verts boxes) (floats)))

;module
(export-symbols '(course-plan course-long way-back piece-turned course-turned piece-middle piece-model piece-bend piece-head course-at box-between piece-boxes course-lamps piece-pack pack-boxes post-boxes course-around course-solids boxes-verts boxes-mesh boxes-row piece-row))
(env-pop)
