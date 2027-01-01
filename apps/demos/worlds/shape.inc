;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the meshes of a level of Worlds, ./board.inc: its floor, with its hole and
; its gaps, its walls, and the frame about it, a cell 1 across, x east, z
; south and y up from the floor
;
; A vertex is its place, its normal, and its mark, ./level_vertex.shader's:
; what it is part of, a +skin, how much of the light from all round reaches
; it, 1 all, less in a corner, and which way its grain runs. How any of it
; looks is a theme's, a pixel shader's, and no matter of this file's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/gpu/shapes.inc")
(import "lib/mesh/solid.inc")
(import "lib/math/random.inc")
(import "./roll.inc")
(import "./marks.inc")

;module
(env-push)

(defun rows-of (rows)
	; (rows-of ((num ...) ...)) -> ((double ...) ...)
	(map (lambda (row) (map (const n2d) row)) rows))

(defq ;how high a wall is and a post, half how thick a post is, and how much
	;is taken off the top's edges
	;a globe's flakes, how many to a cell, and the corners of one, two triangles
	+shape_flakes 16 +shape_spill 0.45d *shape_square* (map (# (map (const n2d) %0)) '((-1 -1) (1 -1) (1 1) (-1 -1) (1 1) (-1 1)))
	+shape_wall 0.5d +shape_post 0.53d +shape_post_half 0.085d +shape_bevel 0.022d
	;the frame, how high, how wide, and the ground it stands on, how far down
	;and how far it goes
	+shape_frame 0.62d +shape_frame_wide 0.42d +shape_down -1.1d +shape_ground 30d
	;how far down a hole and a gap go
	+shape_deep -2.4d
	;how wide the dark by a wall's foot is, and how dark, and by a post's
	+shape_edge 0.2d +shape_dim 0.42d +shape_dim_post 0.6d
	;how long a flipper's bat is, and how thick at its foot and its tip
	+bat_long 0.52d +bat_foot 0.09d +bat_tip 0.055d
	;a crusher's jaw, half how wide, how thick and how high, and half how
	;wide each of the two that push it is
	+jaw_half 0.24d +jaw_thick 0.13d +jaw_high 0.4d +ram_half 0.045d
	;how far off the middle of its cell, each way, a laser's posts are, and
	;half how wide
	+ray_corner 0.38d +ray_post 0.05d
	;how many sides the hole has, and its rim, turned, from its inside to
	;its out, each how far from the edge of the hole and how high
	+shape_round 48 +shape_rim ''((0 -0.07) (0 0.018) (0.016 0.034) (0.05 0.034) (0.075 0))
	;its lid, turned, from its edge in, how far from the middle and how high
	+shape_plate `',(rows-of '((0.34 0.0) (0.34 0.02) (0.27 0.026) (0.25 0.004) (0.22 0.004) (0.2 0.03) (0.09 0.034) (0.075 0.052) (0 0.056)))
	;the water over that: how far from the middle, and how much has gone there
	+shape_lip `',(rows-of '((0.34 1.0) (0.38 0.5) (0.42 0.15) (0.46 0.0)))
	;a bridge: how high it is where it is over a wall, how far from the middle
	;of its end that is, and how much higher it goes for each cell it is long;
	;how far apart its planks are, half how long and how wide one is, and how
	;thick; and the boards down its sides, from where to where
	+shape_bridge 0.6d +shape_ramp 0.44d +shape_arch 0.09d +shape_plank 0.125d +shape_plank_long 0.24d +shape_plank_wide 0.092d +shape_plank_thick 0.035d
	+shape_board 0.24d +shape_board_out 0.27d +shape_board_up 0.09d +shape_board_high 0.15d
	;a roof over a passage: the fewest and the most cells it is long, one to
	;so many cells across a level is, how high it is at the walls and at its
	;ridge, and how far out it goes
	+shape_roof_least 2 +shape_roof_most 4 +shape_roof_cells 5 +shape_eave 0.505d +shape_ridge 0.76d +shape_eave_out 0.55d
	;a chute's arrows: half how wide, how far on the point is, how thick an
	;arm is, and how far over the floor
	+chute_arrow 0.24d +chute_point 0.14d +chute_arm 0.055d +chute_up 0.004d
	;a slope's floor is twisted where it comes up, so it is of so many pieces
	;each way, and an arm of an arrow on it of so many, all of them so near
	;the true height that no arrow is under the floor
	+slope_pieces 8 +slope_arm_pieces 4
	;how far in from its edge a cell is asked how high its floor is
	+shape_within 0.0001d
	;the grain across and along, and that of the floor of a cell with
	;something on it, across but for a look that leaves such a one plain
	+shape_across 0d +shape_along 1d +shape_used 0.25d)

(defun shape-quad (a b c d n skin grain)
	; (shape-quad a b c d n skin grain)
	;four corners, (x y z light) each, going round counter clockwise as seen
	;from in front, as two triangles
	(bind '(nx ny nz) n)
	(each (lambda ((x y z light)) (push out x y z nx ny nz skin light grain)) (list a b c a c d)))

(defun shape-bent (corners skin grain)
	; (shape-bent corners skin grain)
	;as (shape-quad), of a face that bends: each of its four corners has its
	;own way out, (x y z light nx ny nz)
	(bind '(a b c d) corners)
	(each (lambda ((x y z light nx ny nz)) (push out x y z nx ny nz skin light grain)) (list a b c a c d)))

(defun shape-flat (x0 z0 x1 z1 y skin grain l00 l10 l11 l01)
	; (shape-flat x0 z0 x1 z1 y skin grain l00 l10 l11 l01)
	;a level face seen from above, the light of its corners
	(shape-quad (list x0 y z0 l00) (list x0 y z1 l01) (list x1 y z1 l11) (list x1 y z0 l10)
		(const (doubles 0d 1d 0d)) skin grain))

(defun shape-side (x0 z0 x1 z1 y0 y1 skin grain foot)
	; (shape-side x0 z0 x1 z1 y0 y1 skin grain foot)
	;an upright face, its left foot first as seen from in front, foot the
	;light at its foot
	(defq dx (- x1 x0) dz (- z1 z0) k (recip (sqrt (+ (* dx dx) (* dz dz)))))
	(shape-quad (list x0 y0 z0 foot) (list x1 y0 z1 foot) (list x1 y1 z1 1d) (list x0 y1 z0 1d)
		(list (neg (* dz k)) 0d (* dx k)) skin grain))

(defun shape-box (x0 z0 x1 z1 y0 y1 skin grain)
	; (shape-box x0 z0 x1 z1 y0 y1 skin grain)
	;a box, its foot not seen, its top's edges taken off, a lean face each
	(defq b +shape_bevel xa (+ x0 b) xb (- x1 b) za (+ z0 b) zb (- z1 b) y (- y1 b) k (const (sqrt 0.5d)))
	(shape-side x0 z1 x1 z1 y0 y skin grain +shape_dim)
	(shape-side x1 z0 x0 z0 y0 y skin grain +shape_dim)
	(shape-side x1 z1 x1 z0 y0 y skin grain +shape_dim)
	(shape-side x0 z0 x0 z1 y0 y skin grain +shape_dim)
	(shape-quad (list x0 y z1 1d) (list x1 y z1 1d) (list xb y1 zb 1d) (list xa y1 zb 1d) (list 0d k k) skin grain)
	(shape-quad (list x1 y z0 1d) (list x0 y z0 1d) (list xa y1 za 1d) (list xb y1 za 1d) (list 0d k (neg k)) skin grain)
	(shape-quad (list x1 y z1 1d) (list x1 y z0 1d) (list xb y1 za 1d) (list xb y1 zb 1d) (list k k 0d) skin grain)
	(shape-quad (list x0 y z0 1d) (list x0 y z1 1d) (list xa y1 zb 1d) (list xa y1 za 1d) (list (neg k) k 0d) skin grain)
	(shape-flat xa za xb zb y1 skin grain 1d 1d 1d 1d))

(defun shape-wall (cx cz across skin)
	; (shape-wall cx cz across skin)
	;a wall by the middle of its foot, a cell long, so its ends are inside
	;the posts, or the frame, that it goes between, and no gap is seen there
	(defq long 0.5d t +wall_half)
	(if across
		(shape-box (- cx long) (- cz t) (+ cx long) (+ cz t) 0d +shape_wall (n2d skin) +shape_across)
		(shape-box (- cx t) (- cz long) (+ cx t) (+ cz long) 0d +shape_wall (n2d skin) +shape_along)))

(defun shape-out (fnc)
	; (shape-out fnc) -> floats
	;the vertices of all (fnc) makes: a corner put into out is one of solid,
	;a bare one, that the library's shapes go into
	(defq solid (solid-make :t) out (cap 65536 (solid-verts solid)))
	(fnc)
	(nums-convert out (floats)))

(defun shape-turned (x z profile skin)
	; (shape-turned x z profile skin)
	;a shape turned about an upright through x z, (solid-turned): its
	;profile, (radius y) each, goes up the outside of it, so in over its top
	;and down where it is seen from inside
	(solid-turned solid +shape_round 1 (doubles x 0d z) profile (doubles skin 1d +shape_across)))

(defun shape-pit (points)
	; (shape-pit points)
	;the sides of a gap in the floor, down from the points round it, (x z)
	;each, that go round clockwise as seen from above, facing in, and its
	;foot
	(each (lambda (p q)
			(shape-side (first p) (second p) (first q) (second q) +shape_deep 0d (n2d +skin_pit) +shape_across 1d))
		points (cat (rest points) (list (first points))))
	(bind '(x0 z0) (reduce (lambda ((x z) p) (list (min x (first p)) (min z (second p)))) points (first points)))
	(bind '(x1 z1) (reduce (lambda ((x z) p) (list (max x (first p)) (max z (second p)))) points (first points)))
	(shape-flat x0 z0 x1 z1 +shape_deep (n2d +skin_pit) +shape_across 1d 1d 1d 1d))

(defun shape-foot ()
	; (shape-foot) -> floats
	;the foot of the hole, the middle of it at 0 0: not of the floor, as it is
	;gone once a ball drops through
	(shape-out (lambda ()
		(defq r +roll_hole)
		(shape-flat (neg r) (neg r) r r +shape_deep (n2d +skin_pit) +shape_across 1d 1d 1d 1d))))

(defun shape-lid ()
	; (shape-lid) -> floats
	;the lid of the hole in the world it is not open in, the middle of it at
	;0 0: a plate inside its rim, with a groove round it and a boss
	(shape-out (lambda () (shape-turned 0d 0d +shape_plate (n2d +skin_silver)))))

(defun shape-ring (cx cz)
	; (shape-ring cx cz) -> (((x z) (x z)) ...)
	;round a hole in the middle of a cell: a place on its edge, and the one
	;on the cell's that is the same way from the middle
	(map! (lambda ()
			(defq a (/ (* +double_2pi (n2d (!))) (n2d +shape_round)) c (cos a) s (sin a) k (/ 0.5d (max (abs c) (abs s))))
			(list (list (+ cx (* c +roll_hole)) (+ cz (* s +roll_hole))) (list (+ cx (* c k)) (+ cz (* s k)))))
		'() 0 +shape_round))

(defun shape-hole (x z metal)
	; (shape-hole x z metal)
	;a cell's floor with the hole in it, its corner at x z, its rim,
	;+skin_silver or +skin_gold, and its sides from the foot of that, not
	;behind it, where the two would be in one place, down to its own,
	;(shape-foot)
	(defq cx (+ x 0.5d) cz (+ z 0.5d)
		ring (shape-ring cx cz))
	(each (lambda ((p po) (q qo))
			(defq y 0d l 1d)
			(shape-quad (list (first p) y (second p) l) (list (first q) y (second q) l) (list (first qo) y (second qo) l) (list (first po) y (second po) l)
				(const (doubles 0d 1d 0d)) (n2d +skin_floor) +shape_used))
		ring (cat (rest ring) (list (first ring))))
	(shape-turned cx cz (list (list +roll_hole (n2d (second (first +shape_rim)))) (list +roll_hole +shape_deep)) (n2d +skin_pit))
	(shape-turned cx cz (rmap (lambda ((r y)) (list (+ +roll_hole (n2d r)) (n2d y))) +shape_rim) (n2d metal)))

(defun shape-floor (board)
	; (shape-floor board) -> floats
	;the floor of a level, darker by the feet of its walls, its hole, its
	;gaps, the frame round it and the ground that stands on
	(enum-bind +board board w h start hole walls)
	(defq on (board-on board) wide (n2d w) deep (n2d h) e +shape_edge
		;is a wall seen in both worlds: only those darken the floor, or one
		;not seen would show
		shuts (# (= (logand %0 +side_both) +side_both))
		;does one meet at a corner
		meets (lambda (x z)
			(some (lambda ((cx cz way)) (and (<= 0 cx (dec w)) (<= 0 cz (dec h)) (shuts (wall-at walls (+ (* cz w) cx) way))))
				(list (list x z +go_north) (list x z +go_west) (list (dec x) z +go_north) (list x (dec z) +go_west)))))
	(shape-out (lambda ()
		(each! (lambda ()
				(defq cell (!) cx (% cell w) cz (/ cell w) x (n2d cx) z (n2d cz) item (elem-get on cell))
				(cond
					((= cell hole) (shape-hole x z +skin_silver))
					((and item (= (first item) +trick_gap))
						(shape-pit (list (list x z) (list (+ x 1d) z) (list (+ x 1d) (+ z 1d)) (list x (+ z 1d)))))
					(:t (defq grain (if (board-used? board cell) +shape_used +shape_across) shut (map (# (if (shuts (wall-at walls cell %0)) +shape_dim 1d)) (list +go_north +go_east +go_south +go_west))
							xs (list x (+ x e) (- (+ x 1d) e) (+ x 1d)) zs (list z (+ z e) (- (+ z 1d) e) (+ z 1d))
							light (lambda (i j)
								(cond
									((and (find i '(0 3)) (find j '(0 3))) (if (meets (+ cx (/ i 3)) (+ cz (/ j 3))) +shape_dim_post 1d))
									((= i 0) (elem-get shut +go_west)) ((= i 3) (elem-get shut +go_east))
									((= j 0) (elem-get shut +go_north)) ((= j 3) (elem-get shut +go_south))
									(1d))))
						(each! (lambda () (defq j (!))
								(each! (lambda () (defq i (!))
										(shape-flat (elem-get xs i) (elem-get zs j) (elem-get xs (inc i)) (elem-get zs (inc j)) 0d (n2d +skin_floor) grain
											(light i j) (light (inc i) j) (light (inc i) (inc j)) (light i (inc j))))
									'() 0 3))
							'() 0 3))))
			'() 0 (* w h))
		(defq t +wall_half f +shape_frame_wide skin (n2d +skin_frame) y0 +shape_down y1 +shape_frame)
		(shape-box (- t f) (- t f) (- (+ wide f) t) t y0 y1 skin +shape_across)
		(shape-box (- t f) (- deep t) (- (+ wide f) t) (- (+ deep f) t) y0 y1 skin +shape_across)
		(shape-box (- t f) t t (- deep t) y0 y1 skin +shape_along)
		(shape-box (- wide t) t (- (+ wide f) t) (- deep t) y0 y1 skin +shape_along)
		(defq g +shape_ground)
		;the ground all round the frame, none under it, where the hole goes
		(each (lambda ((x0 z0 x1 z1))
				(shape-flat x0 z0 x1 z1 y0 (n2d +skin_ground) +shape_across 1d 1d 1d 1d))
			(list (list (neg g) (neg g) (+ wide g) (- t f)) (list (neg g) (- (+ deep f) t) (+ wide g) (+ deep g))
				(list (neg g) (- t f) (- t f) (- (+ deep f) t)) (list (- (+ wide f) t) (- t f) (+ wide g) (- (+ deep f) t)))))))

(defun board-roofs (board)
	; (board-roofs board) -> ((world cell on long hides) ...)
	;the passages of a level that have a roof, in one of its worlds: a run of
	;cells from one on, each so many on from the last, a wall down both its
	;sides there and none across it. The ball is not seen in it, but is by a
	;switch, as none has one in both. What is under one is nothing, or what
	;does no harm, hides, that a sign on the roof tells of: never what ends a
	;try, or is to be found, or sends the ball away. A few of them, those that
	;hide something first
	(enum-bind +board board w h start hole walls items)
	(defq on (board-on board) runs (list) out (list) under (fill (cap (* w h) (nums)) (* w h) 0)
		many (max 1 (dec (/ w +shape_roof_cells))) seed (rnd-hash (+ (* start 1000) hole) (length items) 9))
	;a bridge has no roof under it
	(each (lambda ((trick cell world way uses to &ignore))
			(when (= trick +trick_bridge)
				(defq step (if (= (/ cell w) (/ to w)) 1 w))
				(times (inc (/ (abs (- to cell)) step)) (elem-set under (+ (min cell to) (* step (!))) 1))))
		items)
	(each (lambda (world)
			(each (lambda (step way)
					(defq left (way-left way) right (way-right way)
						;may a cell have one over it, and is the way on from it clear
						fits (# (and (/= %0 start) (/= %0 hole) (= (elem-get under %0) 0) (wall-stops? walls %0 left world) (wall-stops? walls %0 right world)
							(not (gap-at? on %0)) (or (not (defq item (item-at on %0 world))) (and (item-is? item +trait_gives) (/= (first item) +trick_key)))))
						goes (# (= (logand (wall-at walls %0 way) (logior world (const (neg +side_weak)))) 0)))
					(times (* w h)
						(defq cell (!) long 0 at cell)
						(while (and at (< long +shape_roof_most) (fits at))
							(++ long)
							(setq at (if (goes at) (+ at step))))
						(when (>= long +shape_roof_least)
							(defq hides (some! (# (and (defq item (elem-get on (+ cell (* step (!))))) (bits? (elem-get item +item_world) world) item)) '() :nil 0 long))
							(push runs (list (+ (if hides 0 1000000) (% (>> (rnd-hash-next (rnd-hash seed cell way)) 12) 1000000)) world cell step long hides)))))
				(list 1 w) (list +go_east +go_south)))
		(list +side_light +side_dark))
	(each (lambda ((& &rest run))
			(bind '(world cell step long hides) run)
			(defq mine (map! (# (+ cell (* step (!)))) '() 0 long))
			(when (and (< (length out) many) (every (# (= (elem-get under %0) 0)) mine))
				(each (# (elem-set under %0 1)) mine)
				(push out run)))
		(sort runs (# (- (first %0) (first %1)))))
	out)

(defun shape-corner (x floor z east south ways)
	; (shape-corner x floor z east south ways)
	;a corner of the water's top, (shape-water), so high as the floor there,
	;or below 0 by how much of it has gone down a hole, -1 all
	(push out x floor z 0d 1d 0d east south (n2d ways)))

(defun shape-flake (x soon z u v high round big)
	; (shape-flake x soon z u v high round big)
	;a corner of a flake, (shape-flakes)
	(push out x soon z u v high round big 0d))

(defun shape-flakes (board)
	; (shape-flakes board) -> floats
	;the snow of a level in a globe, ./flake_vertex.shader's, each flake a
	;square: where it lies, and with that how soon it is shaken up; which
	;corner, and how high it goes; how far round, and how big, all 0 to 1.
	;None lies over a pit, nor the hole
	(enum-bind +board board w h start hole)
	(defq on (board-on board) part (# (/ (n2d (random 1000)) 1000d)))
	(shape-out (lambda ()
		(each! (lambda ()
				(defq cell (!) item (elem-get on cell) cx (n2d (% cell w)) cz (n2d (/ cell w)))
				(unless (or (= cell hole) (and item (= (first item) +trick_gap)))
					(times +shape_flakes
						(defq x (+ cx (part)) z (+ cz (part)) soon (part) high (part) round (part) big (part))
						(each (lambda ((u v)) (shape-flake x soon z u v high round big)) *shape_square*))))
			'() 0 (* w h)))))

(defun shape-spilt (across line from to)
	; (shape-spilt across line from to)
	;the floor by a straight of walls, (shape-spill), to +shape_spill off it:
	;each corner so far to a side of it, so far along it, and how long it is
	(defq long (n2d (- to from)) l (n2d line))
	(each (lambda ((u v))
			(defq side (* u +shape_spill) at (if (< v 0d) (neg +shape_spill) (+ long +shape_spill)) by (+ l side) on (+ (n2d from) at))
			(push out (if across on by) 0.004d (if across by on) 0d 1d 0d side at long))
		*shape_square*))

(defun shape-spill (board world)
	; (shape-spill board world) -> floats
	;where the light of walls that glow falls, ./spill.shader's, those there
	;are in a world, but for steel, the weak and gates: one piece for each
	;straight of them, so there is no more of it where one goes on from another
	(enum-bind +board board w h start hole walls)
	(shape-out (lambda ()
		(each (lambda (way across lines steps)
				(defq line 1)
				(while (< line lines)
					(defq step 0 from :nil)
					(while (<= step steps)
						(defq val (if (< step steps) (wall-at walls (if across (+ (* line w) step) (+ (* step w) line)) way) 0)
							there (and (wall-stays? val world) (not (bits? val +side_steel))))
						(cond
							((and there (not from)) (setq from step))
							((and from (not there)) (shape-spilt across line from step) (setq from :nil)))
						(++ step))
					(++ line)))
			(list +go_north +go_west) '(:t :nil) (list h w) (list w h)))))

(defun shape-water (board world)
	; (shape-water board world) -> floats
	;the top of the water of a level in one world, ./water_vertex.shader's:
	;at each corner how much it heaps up there, east and south, (roll-heap)
	;and (roll-share),
	;of the cells that meet there and are open to each other, so it has no
	;step in it from one to the next. None over a pit, nor the hole. Each is
	;as high as the floor under it, so what is over a slope or a chute, in
	;smaller pieces, is as deep as it is there. It goes down to nothing at
	;the side of a pit, over half a cell, as it falls in, and at the hole, in
	;the world that is open in, all at its rim, +shape_lip: it stands up to
	;that, or it is a bare strip by the water next to it. A gate leaks, (water-stops?), so it is the same
	;with one shut or open
	(enum-bind +board board w h start hole walls)
	(defq on (board-on board) runs (map! (# (roll-run walls w (!) world)) '() 0 (* w h)) open? (# (not (water-stops? walls %0 %1 world))) shared (roll-share walls w h world)
		gap? (# (and (elem-get on %0) (= (first (elem-get on %0)) +trick_gap))))
	(shape-out (lambda ()
		(each! (lambda ()
				(defq cell (!) item (elem-get on cell) cx (% cell w) cz (/ cell w) x (n2d cx) z (n2d cz) run (elem-get runs cell) ways (roll-open walls cell world)
					;how much at its corners, by row, and is it by a pit
					heaps (map (lambda ((across down))
							(defq way_x (if (= across 0) +go_west +go_east) way_z (if (= down 0) +go_north +go_south) way_x_back (if (= across 0) +go_east +go_west) way_z_back (if (= down 0) +go_south +go_north) by_x (if (= across 0) (dec cell) (inc cell)) by_z (if (= down 0) (- cell w) (+ cell w))
								to_x (open? cell way_x) to_z (open? cell way_z) past_x (and to_x (open? by_x way_z)) past_z (and to_z (open? by_z way_x))
								past (+ by_x (- by_z cell)) meets (list cell))
							(if (or to_x (and past_z (open? past way_z_back))) (push meets by_x))
							(if (or to_z (and past_x (open? past way_x_back))) (push meets by_z))
							(if (or past_x past_z) (push meets past))
							(defq all (map (# (map (const +) (roll-heap (elem-get runs %0) (+ x (n2d across)) (+ z (n2d down))) (elem-get shared %0))) meets) k (recip (n2d (length all))))
							(list (* k (reduce (# (+ %0 (first %1))) all 0d)) (* k (reduce (# (+ %0 (second %1))) all 0d)) (some gap? meets)))
						'((0 0) (1 0) (0 1) (1 1)))
					;how much of it has gone, at each half of a cell, by row
					gone (map (# (if %0 1d 0d)) (cat
						(list (third (first heaps)) (and (open? cell +go_north) (gap? (- cell w))) (third (second heaps)))
						(list (and (open? cell +go_west) (gap? (dec cell))) :nil (and (open? cell +go_east) (gap? (inc cell))))
						(list (third (third heaps)) (and (open? cell +go_south) (gap? (+ cell w))) (third (elem-get heaps 3)))))
					put (lambda ((px pz &optional fallen))
						(defq u (- px x) v (- pz z) at (lambda (i) (defq each_of (map (# (elem-get %0 i)) heaps))
								(bind '(a b c d) each_of)
								(+ (* (- 1d v) (+ a (* u (- b a)))) (* v (+ c (* u (- d c)))))))
						;what is on the edge of a cell is of this one
						(defq slope (if leans (slope-at w on (list (+ x (max +shape_within (min (- 1d +shape_within) u))) 0d (+ z (max +shape_within (min (- 1d +shape_within) v)))) world)))
						(shape-corner px (cond (slope (second slope)) (fallen (neg fallen)) ((neg (gone-at u v)))) pz (at 0) (at 1) ways))
					gone-at (lambda (u v)
						(defq i (min 1 (n2i (* u 2d))) j (min 1 (n2i (* v 2d))) fu (- (* u 2d) (n2d i)) fv (- (* v 2d) (n2d j)) k (+ i (* j 3)))
						(bind '(a b & c d) (slice gone k (+ k 5)))
						(+ (* (- 1d fv) (+ a (* fu (- b a)))) (* fv (+ c (* fu (- d c))))))
					quad (lambda (a b c d) (each put (list a b c a c d)))
					leans (play-slope on cell world) pieces (if leans +slope_pieces 2) size (recip (n2d pieces)))
				(cond
					((board-out? board cell world)
						;out from the edge of the hole, a ring at a time, each so far and with so much of it gone
						(defq ring (shape-ring (+ x 0.5d) (+ z 0.5d)) mid (list (+ x 0.5d) (+ z 0.5d))
							at (lambda ((far fallen) p) (cat (map (# (+ %0 (* (- %1 %0) (/ far +roll_hole)))) mid p) (list fallen))))
						(each (lambda ((p po) (q qo))
								(each (lambda (in out_to) (quad (at in p) (at in q) (at out_to q) (at out_to p))) +shape_lip (rest +shape_lip))
								(defq end (last +shape_lip))
								(quad (at end p) (at end q) qo po))
							ring (cat (rest ring) (list (first ring)))))
					((gap? cell))
					(:t (times (* pieces pieces)
							(defq x0 (+ x (* size (n2d (% (!) pieces)))) z0 (+ z (* size (n2d (/ (!) pieces)))) x1 (+ x0 size) z1 (+ z0 size))
							(quad (list x0 z0) (list x0 z1) (list x1 z1) (list x1 z0))))))
			'() 0 (* w h)))))

(defun shape-roof (x z east long)
	; (shape-roof x z east long)
	;a roof from the middle of the end of a passage, so many cells along it:
	;two slopes from its walls up to a ridge, and a gable at each end
	(defq a 0d b (n2d long) e +shape_eave_out k (recip (sqrt (+ (* e e) (* (- +shape_ridge +shape_eave) (- +shape_ridge +shape_eave))))) up (* e k) out_it (* (- +shape_ridge +shape_eave) k)
		at (lambda (s v y) (list (+ x (if east s (neg v))) y (+ z (if east v s)) 1d))
		to_way (lambda (s v y) (if east (list s y v) (list (neg v) y s)))
		skin (n2d +skin_wall) grain (if east +shape_across +shape_along))
	(shape-quad (at a a +shape_ridge) (at a e +shape_eave) (at b e +shape_eave) (at b a +shape_ridge) (to_way a out_it up) skin grain)
	(shape-quad (at a (neg e) +shape_eave) (at a a +shape_ridge) (at b a +shape_ridge) (at b (neg e) +shape_eave) (to_way a (neg out_it) up) skin grain)
	(shape-quad (at b e +shape_eave) (at b (neg e) +shape_eave) (at b a +shape_ridge) (at b a +shape_ridge) (to_way 1d a a) skin grain)
	(shape-quad (at a (neg e) +shape_eave) (at a e +shape_eave) (at a a +shape_ridge) (at a a +shape_ridge) (to_way -1d a a) skin grain))

(defun shape-walls (board world)
	; (shape-walls board world) -> floats
	;the walls inside a level's frame seen in one world only, +side_light or
	;+side_dark, or in both, +side_both, and the posts between them: one is
	;of both if walls of each meet there. A weak wall is not one of them,
	;(shape-weak), nor a gate, (shape-gate), but its posts are. The roofs of
	;that world are
	(enum-bind +board board w h start hole walls)
	(shape-out (lambda ()
		(defq posts (fill (cap (* w h) (nums)) (* w h) 0)
			post (# (elem-set posts %0 (logior (elem-get posts %0) %1))))
		(each! (lambda ()
				(defq cell (!) cx (% cell w) cz (/ cell w) x (n2d cx) z (n2d cz))
				(each (lambda (way across)
						(when (and (> (if across cz cx) 0) (/= 0 (defq val (wall-at walls cell way))))
							(post cell (logand val +side_both))
							(defq on (+ cell (if across 1 w)))
							(if (< (if across cx cz) (dec (if across w h))) (post on (logand val +side_both)))
							(and (= (logand val (const (logior +side_both +side_opens))) world)
								(shape-wall (if across (+ x 0.5d) x) (if across z (+ z 0.5d)) across (if (bits? val +side_steel) +skin_steel +skin_wall)))))
					(list +go_north +go_west) '(:t :nil)))
			'() 0 (* w h))
		(each (lambda (val)
				(when (and (/= val 0) (= val world))
					(defq x (n2d (% (!) w)) z (n2d (/ (!) w)) p +shape_post_half)
					(and (> (% (!) w) 0) (>= (!) w)
						(shape-box (- x p) (- z p) (+ x p) (+ z p) 0d +shape_post (n2d +skin_wall) +shape_across))))
			posts)
		(each (lambda ((there cell step long &ignore))
				(defq x (n2d (% cell w)) z (n2d (/ cell w)) east (= step 1))
				(if (= there world) (shape-roof (if east x (+ x 0.5d)) (if east (+ z 0.5d) z) east long)))
			(if (= world +side_both) '() (board-roofs board))))))

(defun bridge-rise (along long)
	; (bridge-rise along long) -> double
	;how high a bridge so long is that far along it: a ramp up, an arch, and a
	;ramp down
	(defq in (min along (- long along)) arch (- long (* 2d +shape_ramp)))
	(cond
		((<= in 0d) 0d)
		((< in +shape_ramp) (/ (* +shape_bridge in) +shape_ramp))
		(:t (+ +shape_bridge (* +shape_arch long (sin (/ (* +double_pi (- along +shape_ramp)) arch)))))))

(defun bridge-ride (along long)
	; (bridge-ride along long) -> double
	;how high what rolls on it is over the floor: on the higher of what is
	;just ahead of it and just behind
	(reduce (# (max %0 (bridge-rise (+ along %1) long))) (const (doubles -0.1d 0d 0.1d)) 0d))

(defun shape-chute (put back on lx lz)
	; (shape-chute put back on lx lz)
	;a cell of a chute, with so many of it behind and so many on, put as
	;(shape-slopes) has it: its floor, up to the top if it is the first and
	;down, and its arrows
	(defq long (n2d (+ back 1 on)) wide +slope_wall
		high (# (chute-high (+ (n2d back) %0 0.5d) long))
		normal (lambda (from to)
			(defq lean (/ (- (high from) (high to)) (- to from)) k (recip (sqrt (+ 1d (* lean lean)))))
			(list (* lx lean k) k (* lz lean k)))
		;a face from side to side, or an arm of an arrow, its foot and its tip
		;so far on
		face (lambda (t0 t1 from0 from1 deep up skin)
			(defq at (# (put %0 %1 (+ (high %1) up) 1d)))
			(shape-quad (at t0 from0) (at t1 from1) (at t1 (+ from1 deep)) (at t0 (+ from0 deep)) (normal (max -0.5d (min from0 from1)) (+ (max from0 from1) deep)) (n2d skin) +shape_used))
		top (if (= back 0) (- +chute_rise 0.5d) -0.5d))
	(if (= back 0) (face (neg wide) wide -0.5d -0.5d +chute_rise 0d +skin_floor))
	(face (neg wide) wide top top (- 0.5d top) 0d +skin_floor)
	(each (lambda (from)
			(when (>= from top)
				(face (neg +chute_arrow) 0d from (+ from +chute_point) +chute_arm +chute_up +skin_gold)
				(face 0d +chute_arrow (+ from +chute_point) from +chute_arm +chute_up +skin_gold)))
		(const (doubles -0.45d -0.117d 0.216d))))

(defun shape-slopes (board world)
	; (shape-slopes board world) -> floats
	;the floor of each slope there is in a world, over the level's own: high
	;by the one wall and down to nothing at the other side, and up from
	;nothing at either end of it; and of each chute, from wall to wall. Arrows
	;of brass let into them point the way they lean
	(defq w (first board) on (board-on board))
	(shape-out (lambda ()
		(each (lambda (item)
				(when (and (item-is? item +trait_leans) (bits? (elem-get item +item_world) world))
					(defq cell (second item) way (elem-get item +item_way) mid (roll-at w cell) side (way-right way))
					(bind '(lx lz) (map (const n2d) (elem-get *roll_ways* way)))
					(bind '(ax az) (map (const n2d) (elem-get *roll_ways* side)))
					;a corner so far along the passage and so far over to where a
					;slope leans, or so far to a side and so far down a chute
					(defq put (lambda (t over y light) (list (+ (first mid) (* ax t) (* lx over)) y (+ (third mid) (* az t) (* lz over)) light)))
					(if (= (first item) +trick_slope)
						(progn
							(defq much (# (slope-much w on cell world %0)) wall +slope_wall
								;a face, its corners each so far along and over, the way
								;out of each by how much of the slope there is, and by
								;how that comes up at an end of it
								face (lambda (up skin &rest at)
									(bind '((t0 &ignore) (t1 &ignore) &ignore) at)
									(defq comes (/ (- (much t0) (much t1)) (- t1 t0)))
									(shape-bent (map (lambda ((t over))
											(defq k (much t) lean (* k (const (/ +slope_high (* 2d +slope_wall)))) rise (* comes (slope-high 1d over)) s (recip (sqrt (+ 1d (* lean lean) (* rise rise)))))
											(cat (put t over (+ up (slope-high k over)) 1d) (list (* (+ (* lx lean) (* ax rise)) s) s (* (+ (* lz lean) (* az rise)) s)))) at)
										(n2d skin) +shape_used)))
							(times (* +slope_pieces +slope_pieces)
								(defq size (const (recip (n2d +slope_pieces))) from (- (* (n2d (% (!) +slope_pieces)) size) 0.5d) to (+ from size)
									near (* wall (- (* (n2d (/ (!) +slope_pieces)) size 2d) 1d)) far (+ near (* wall size 2d)))
								(face 0d +skin_floor (list from near) (list to near) (list to far) (list from far)))
							(defq arm (lambda (t0 from0 t1 from1)
								(times +slope_arm_pieces
									(defq size (const (recip (n2d +slope_arm_pieces))) k (* (n2d (!)) size)
										ta (+ t0 (* (- t1 t0) k)) tb (+ ta (* (- t1 t0) size)) fa (+ from0 (* (- from1 from0) k)) fb (+ fa (* (- from1 from0) size)))
									(face +chute_up +skin_gold (list ta fa) (list tb fb) (list tb (+ fb +chute_arm)) (list ta (+ fa +chute_arm))))))
							(each (lambda (from)
									(arm (neg +chute_arrow) from 0d (+ from +chute_point))
									(arm 0d (+ from +chute_point) +chute_arrow from))
								(const (doubles -0.32d 0.05d))))
						(shape-chute put (slope-runs w on cell world (way-back way)) (slope-runs w on cell world way) lx lz))))
			(elem-get board +board_items)))))

(defun shape-bridges (board world)
	; (shape-bridges board world) -> floats
	;the bridges there are in one world, +side_light or +side_dark, each once
	(defq w (first board) count 0)
	(shape-out (lambda ()
		(each (lambda ((trick cell there way uses to &ignore))
				;which of the level's it is, by which its boards have a colour
				(and (= trick +trick_bridge) (< cell to) (++ count))
				(when (and (= trick +trick_bridge) (= there world) (< cell to))
					(defq east (= (/ cell w) (/ to w)) long (n2d (if east (- to cell) (/ (- to cell) w)))
						cx (+ (n2d (% cell w)) 0.5d) cz (+ (n2d (/ cell w)) 0.5d) none 0d
						;a place and a way by how far along it, how far to its right,
						;and how high
						at (lambda (s v y) (list (+ cx (if east s (neg v))) (max none y) (+ cz (if east v s)) 1d))
						to_way (lambda (s v y) (if east (list s y v) (list (neg v) y s)))
						;a piece of it, from there to there along and across, its top so
						;far over the bridge's and so thick
						piece (lambda (s0 s1 v0 v1 up thick skin grain ends)
							(defq y0 (+ (bridge-rise s0 long) up) y1 (+ (bridge-rise s1 long) up) l0 (- y0 thick) l1 (- y1 thick)
								slope (/ (- y1 y0) (- s1 s0)) k (recip (sqrt (+ 1d (* slope slope)))))
							(shape-quad (at s0 v0 y0) (at s0 v1 y0) (at s1 v1 y1) (at s1 v0 y1) (to_way (neg (* slope k)) none k) skin grain)
							(shape-quad (at s0 v1 l0) (at s1 v1 l1) (at s1 v1 y1) (at s0 v1 y0) (to_way none 1d none) skin grain)
							(shape-quad (at s1 v0 l1) (at s0 v0 l0) (at s0 v0 y0) (at s1 v0 y1) (to_way none -1d none) skin grain)
							(when ends
								(shape-quad (at s1 v1 l1) (at s1 v0 l1) (at s1 v0 y1) (at s1 v1 y1) (to_way 1d none none) skin grain)
								(shape-quad (at s0 v0 l0) (at s0 v1 l0) (at s0 v1 y0) (at s0 v0 y0) (to_way -1d none none) skin grain))))
					(times (* 8 (n2i long))
						(defq s (* (n2d (!)) +shape_plank) gap (* (- +shape_plank +shape_plank_wide) 0.5d)
							;a tone of its own, and which way its grain runs
							tone (+ (/ (n2d (% (* (+ (!) cell) 37) 53)) 54d) (if east none 1d)))
						(piece (+ s gap) (- (+ s +shape_plank) gap) (neg +shape_plank_long) +shape_plank_long none +shape_plank_thick (n2d +skin_wall) tone :t)
						(piece s (+ s +shape_plank) +shape_board +shape_board_out +shape_board_up +shape_board_high (n2d +skin_steel) (n2d count) :nil)
						(piece s (+ s +shape_plank) (neg +shape_board_out) (neg +shape_board) +shape_board_up +shape_board_high (n2d +skin_steel) (n2d count) :nil))
					;a post at each of its corners
					(each (lambda (s)
							(each (lambda (v)
									(bind '(x & z &ignore) (at s v none))
									(defq p 0.03d)
									(shape-box (- x p) (- z p) (+ x p) (+ z p) none 0.2d (n2d +skin_gold) none))
								(list +shape_board_out (neg +shape_board_out))))
						(list none long))))
			(elem-get board +board_items)))))

(defun shape-weak ()
	; (shape-weak) -> floats
	;a weak wall along x, by the middle of its foot: three boards with the
	;light let through between them
	(shape-out (lambda ()
		(defq long (- 0.5d +shape_post_half) t (* +wall_half 0.7d) step (/ (* 2d long) 3d) gap 0.018d)
		(times 3
			(defq x (+ (neg long) (* (n2d (!)) step)))
			(shape-box (+ x gap) (neg t) (- (+ x step) gap) t 0d (* +shape_wall 0.86d) (n2d +skin_wall) +shape_along)))))

(defun shape-gate ()
	; (shape-gate) -> floats
	;a gate along x, by the middle of its foot, a little thicker than a wall,
	;its ends in its posts as a wall's are
	(shape-out (lambda ()
		(defq long 0.5d t (* +wall_half 1.25d))
		(shape-box (neg long) (neg t) long t 0d (* +shape_wall 0.96d) (n2d +skin_steel) +shape_across))))

(defun shape-bat ()
	; (shape-bat) -> floats
	;a flipper's bat along x, the middle of what it turns on at 0 0, round at
	;both ends and thinner at its far one, the edge of its top taken off
	(shape-out (lambda ()
		(defq k (const (sqrt 0.5d)) skin (n2d +skin_floor) one 1d y 0.16d top 0.22d in 0.035d
			half (/ +shape_round 2)
			;a point round its edge, half of them round the one end, so far in
			point (lambda (i off)
				(defq far (<= i half) a (- (/ (* +double_2pi (n2d (if far i (dec i)))) (n2d +shape_round)) +double_hpi) r (- (if far +bat_tip +bat_foot) off))
				(list (+ (* r (cos a)) (if far +bat_long 0d)) (* r (sin a)) (cos a) (sin a))))
		(each! (lambda ()
				(defq i (!) j (% (inc i) (+ +shape_round 2)))
				(bind '(ax az nx nz) (point i 0d))
				(bind '(bx bz mx mz) (point j 0d))
				(bind '(cx cz &ignore) (point i in))
				(bind '(dx dz &ignore) (point j in))
				(defq x (* (+ nx mx) 0.5d) z (* (+ nz mz) 0.5d))
				(shape-quad (list bx 0d bz one) (list ax 0d az one) (list ax y az one) (list bx y bz one) (list x 0d z) skin one)
				(shape-quad (list bx y bz one) (list ax y az one) (list cx top cz one) (list dx top dz one) (list (* x k) k (* z k)) skin one)
				(shape-quad (list 0d top 0d one) (list 0d top 0d one) (list dx top dz one) (list cx top cz one)
					(const (doubles 0d 1d 0d)) skin one))
			'() 0 (+ +shape_round 2)))))

(defun shape-jaw ()
	; (shape-jaw) -> floats
	;a crusher's jaw, its face along x at z 0 and the rest of it behind
	(shape-out (lambda ()
		(shape-box (neg +jaw_half) 0d +jaw_half +jaw_thick 0.02d +jaw_high (n2d +skin_steel) +shape_across))))

(defun shape-ram ()
	; (shape-ram) -> floats
	;what pushes a jaw, 1 long from z 0, to be made as long as it is out
	(shape-out (lambda ()
		(each (# (shape-box (- %0 +ram_half) 0d (+ %0 +ram_half) 1d 0.1d 0.24d (n2d +skin_steel) +shape_across))
			(const (doubles -0.11d 0.11d))))))

(defun shape-plate ()
	; (shape-plate) -> floats
	;the plate a crusher shuts over, from the one wall to the other along z
	(shape-out (lambda ()
		(shape-box (neg +jaw_half) (neg 0.44d) +jaw_half 0.44d 0d 0.014d (n2d +skin_steel) +shape_across))))

(defun shape-ray ()
	; (shape-ray) -> floats
	;a beam along x, 1 each way from its middle, to be made as thin as it is
	(shape-out (lambda ()
		(shape-box -1d -1d 1d 1d -1d 1d (n2d +skin_steel) +shape_across))))

(defun shape-emitters ()
	; (shape-emitters) -> floats
	;what a laser's beams come out of and go to, one in each corner of its cell
	(shape-out (lambda ()
		(each (lambda ((x z))
				(defq cx (* x +ray_corner) cz (* z +ray_corner))
				(shape-box (- cx +ray_post) (- cz +ray_post) (+ cx +ray_post) (+ cz +ray_post) 0d 0.3d (n2d +skin_steel) +shape_across))
			(list (list -1d -1d) (list 1d -1d) (list -1d 1d) (list 1d 1d))))))

(defun shape-puck ()
	; (shape-puck) -> floats
	;a disc 1 in radius, its foot at 0 and its top at 1, its edge taken off,
	;what a thing of a level stands on or is; its edge is lit as a rounder one
	;than it is, so it is not (shape-turned)'s
	(shape-out (lambda ()
		(defq r 0.93d y 0.75d k (const (sqrt 0.5d)) skin (n2d +skin_floor) one 1d)
		(each! (lambda ()
				(defq a (/ (* +double_2pi (n2d (!))) (n2d +shape_round)) b (/ (* +double_2pi (n2d (inc (!)))) (n2d +shape_round))
					ca (cos a) sa (sin a) cb (cos b) sb (sin b) cm (cos (* (+ a b) 0.5d)) sm (sin (* (+ a b) 0.5d)))
				(shape-quad (list cb 0d sb one) (list ca 0d sa one) (list ca y sa one) (list cb y sb one) (list cm 0d sm) skin one)
				(shape-quad (list cb y sb one) (list ca y sa one) (list (* ca r) one (* sa r) one) (list (* cb r) one (* sb r) one) (list (* cm k) k (* sm k)) skin one)
				(shape-quad (list 0d one 0d one) (list 0d one 0d one) (list (* cb r) one (* sb r) one) (list (* ca r) one (* sa r) one)
					(const (doubles 0d 1d 0d)) skin one))
			'() 0 +shape_round))))

(defun shape-ball ()
	; (shape-ball) -> floats
	;a ball 1 in radius, lib/gpu/shapes.inc's (globe-verts), each vertex its
	;own normal
	(defq from (nums-convert (globe-verts 64 32) (doubles)) out (cap (* (/ (length from) 5) 9) (doubles)) one 1d none 0d)
	(each! (lambda ()
			(defq i (* (!) 5) x (elem-get from i) y (elem-get from (inc i)) z (elem-get from (+ i 2)))
			(push out x y z x y z none one none))
		'() 0 (/ (length from) 5))
	(nums-convert out (floats)))

;module
(export-symbols '(*shape_square* +shape_spill shape-spilt shape-spill shape-chute shape-slopes shape-flake +shape_flakes shape-flakes shape-ray shape-emitters shape-jaw shape-ram shape-plate shape-bat shape-water +shape_wall shape-floor +shape_ridge board-roofs shape-walls shape-bridges bridge-rise bridge-ride shape-weak shape-gate shape-foot shape-lid shape-puck shape-ball))
(env-pop)
