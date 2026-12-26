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

;what a face is part of, ./theme.shader has them too
(enums +skin 0
	(enum floor wall frame pit ground silver gold steel))

;module
(env-push)

(defun rows-of (rows)
	; (rows-of ((num ...) ...)) -> ((double ...) ...)
	(map (lambda (row) (map (const n2d) row)) rows))

(defq ;how high a wall is and a post, half how thick a post is, and how much
	;is taken off the top's edges
	;a globe's flakes, how many to a cell, and the corners of one, two triangles
	+shape_flakes 16 +shape_spill (n2d 0.45) *shape_square* (map (# (map (const n2d) %0)) '((-1 -1) (1 -1) (1 1) (-1 -1) (1 1) (-1 1)))
	+shape_wall +double_1/2 +shape_post (n2d 0.53) +shape_post_half (n2d 0.085) +shape_bevel (n2d 0.022)
	;the frame, how high, how wide, and the ground it stands on, how far down
	;and how far it goes
	+shape_frame (n2d 0.62) +shape_frame_wide (n2d 0.42) +shape_down (n2d -1.1) +shape_ground (n2d 30)
	;how far down a hole and a gap go
	+shape_deep (n2d -2.4)
	;how wide the dark by a wall's foot is, and how dark, and by a post's
	+shape_edge (n2d 0.2) +shape_dim (n2d 0.42) +shape_dim_post (n2d 0.6)
	;how long a flipper's bat is, and how thick at its foot and its tip
	+bat_long (n2d 0.52) +bat_foot (n2d 0.09) +bat_tip (n2d 0.055)
	;a crusher's jaw, half how wide, how thick and how high, and half how
	;wide each of the two that push it is
	+jaw_half (n2d 0.24) +jaw_thick (n2d 0.13) +jaw_high (n2d 0.4) +ram_half (n2d 0.045)
	;how far off the middle of its cell, each way, a laser's posts are, and
	;half how wide
	+ray_corner (n2d 0.38) +ray_post (n2d 0.05)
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
	+shape_bridge (n2d 0.6) +shape_ramp (n2d 0.44) +shape_arch (n2d 0.09) +shape_plank +double_1/8 +shape_plank_long (n2d 0.24) +shape_plank_wide (n2d 0.092) +shape_plank_thick (n2d 0.035)
	+shape_board (n2d 0.24) +shape_board_out (n2d 0.27) +shape_board_up (n2d 0.09) +shape_board_high (n2d 0.15)
	;a roof over a passage: the fewest and the most cells it is long, one to
	;so many cells across a level is, how high it is at the walls and at its
	;ridge, and how far out it goes
	+shape_roof_least 2 +shape_roof_most 4 +shape_roof_cells 5 +shape_eave (n2d 0.505) +shape_ridge (n2d 0.76) +shape_eave_out (n2d 0.55)
	;a chute's arrows: half how wide, how far on the point is, how thick an
	;arm is, and how far over the floor
	+chute_arrow (n2d 0.24) +chute_point (n2d 0.14) +chute_arm (n2d 0.055) +chute_up (n2d 0.004)
	;a slope's floor is twisted where it comes up, so it is of so many pieces
	;each way, and an arm of an arrow on it of so many, all of them so near
	;the true height that no arrow is under the floor
	+slope_pieces 8 +slope_arm_pieces 4
	;how far in from its edge a cell is asked how high its floor is
	+shape_within (n2d 0.0001)
	;the grain across and along, and that of the floor of a cell with
	;something on it, across but for a look that leaves such a one plain
	+shape_across +double_0 +shape_along +double_1 +shape_used +double_1/4)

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
		(const (doubles +double_0 +double_1 +double_0)) skin grain))

(defun shape-side (x0 z0 x1 z1 y0 y1 skin grain foot)
	; (shape-side x0 z0 x1 z1 y0 y1 skin grain foot)
	;an upright face, its left foot first as seen from in front, foot the
	;light at its foot
	(defq dx (- x1 x0) dz (- z1 z0) k (recip (sqrt (+ (* dx dx) (* dz dz)))))
	(shape-quad (list x0 y0 z0 foot) (list x1 y0 z1 foot) (list x1 y1 z1 +double_1) (list x0 y1 z0 +double_1)
		(list (neg (* dz k)) +double_0 (* dx k)) skin grain))

(defun shape-box (x0 z0 x1 z1 y0 y1 skin grain)
	; (shape-box x0 z0 x1 z1 y0 y1 skin grain)
	;a box, its foot not seen, its top's edges taken off, a lean face each
	(defq b +shape_bevel xa (+ x0 b) xb (- x1 b) za (+ z0 b) zb (- z1 b) y (- y1 b) k (const (sqrt +double_1/2)))
	(shape-side x0 z1 x1 z1 y0 y skin grain +shape_dim)
	(shape-side x1 z0 x0 z0 y0 y skin grain +shape_dim)
	(shape-side x1 z1 x1 z0 y0 y skin grain +shape_dim)
	(shape-side x0 z0 x0 z1 y0 y skin grain +shape_dim)
	(shape-quad (list x0 y z1 +double_1) (list x1 y z1 +double_1) (list xb y1 zb +double_1) (list xa y1 zb +double_1) (list +double_0 k k) skin grain)
	(shape-quad (list x1 y z0 +double_1) (list x0 y z0 +double_1) (list xa y1 za +double_1) (list xb y1 za +double_1) (list +double_0 k (neg k)) skin grain)
	(shape-quad (list x1 y z1 +double_1) (list x1 y z0 +double_1) (list xb y1 za +double_1) (list xb y1 zb +double_1) (list k k +double_0) skin grain)
	(shape-quad (list x0 y z0 +double_1) (list x0 y z1 +double_1) (list xa y1 zb +double_1) (list xa y1 za +double_1) (list (neg k) k +double_0) skin grain)
	(shape-flat xa za xb zb y1 skin grain +double_1 +double_1 +double_1 +double_1))

(defun shape-wall (cx cz across skin)
	; (shape-wall cx cz across skin)
	;a wall by the middle of its foot, a cell long, so its ends are inside
	;the posts, or the frame, that it goes between, and no gap is seen there
	(defq long +double_1/2 t +wall_half)
	(if across
		(shape-box (- cx long) (- cz t) (+ cx long) (+ cz t) +double_0 +shape_wall (n2d skin) +shape_across)
		(shape-box (- cx t) (- cz long) (+ cx t) (+ cz long) +double_0 +shape_wall (n2d skin) +shape_along)))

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
	(solid-turned solid +shape_round 1 (doubles x +double_0 z) profile (doubles skin +double_1 +shape_across)))

(defun shape-pit (points)
	; (shape-pit points)
	;the sides of a gap in the floor, down from the points round it, (x z)
	;each, that go round clockwise as seen from above, facing in, and its
	;foot
	(each (lambda (p q)
			(shape-side (first p) (second p) (first q) (second q) +shape_deep +double_0 (n2d +skin_pit) +shape_across +double_1))
		points (cat (rest points) (list (first points))))
	(bind '(x0 z0) (reduce (lambda ((x z) p) (list (min x (first p)) (min z (second p)))) points (first points)))
	(bind '(x1 z1) (reduce (lambda ((x z) p) (list (max x (first p)) (max z (second p)))) points (first points)))
	(shape-flat x0 z0 x1 z1 +shape_deep (n2d +skin_pit) +shape_across +double_1 +double_1 +double_1 +double_1))

(defun shape-foot ()
	; (shape-foot) -> floats
	;the foot of the hole, the middle of it at 0 0: not of the floor, as it is
	;gone once a ball drops through
	(shape-out (lambda ()
		(defq r +roll_hole)
		(shape-flat (neg r) (neg r) r r +shape_deep (n2d +skin_pit) +shape_across +double_1 +double_1 +double_1 +double_1))))

(defun shape-lid ()
	; (shape-lid) -> floats
	;the lid of the hole in the world it is not open in, the middle of it at
	;0 0: a plate inside its rim, with a groove round it and a boss
	(shape-out (lambda () (shape-turned +double_0 +double_0 +shape_plate (n2d +skin_silver)))))

(defun shape-ring (cx cz)
	; (shape-ring cx cz) -> (((x z) (x z)) ...)
	;round a hole in the middle of a cell: a place on its edge, and the one
	;on the cell's that is the same way from the middle
	(map! (lambda ()
			(defq a (/ (* +double_2pi (n2d (!))) (n2d +shape_round)) c (cos a) s (sin a) k (/ +double_1/2 (max (abs c) (abs s))))
			(list (list (+ cx (* c +roll_hole)) (+ cz (* s +roll_hole))) (list (+ cx (* c k)) (+ cz (* s k)))))
		'() 0 +shape_round))

(defun shape-hole (x z metal)
	; (shape-hole x z metal)
	;a cell's floor with the hole in it, its corner at x z, its rim,
	;+skin_silver or +skin_gold, and its sides from the foot of that, not
	;behind it, where the two would be in one place, down to its own,
	;(shape-foot)
	(defq cx (+ x +double_1/2) cz (+ z +double_1/2)
		ring (shape-ring cx cz))
	(each (lambda ((p po) (q qo))
			(defq y +double_0 l +double_1)
			(shape-quad (list (first p) y (second p) l) (list (first q) y (second q) l) (list (first qo) y (second qo) l) (list (first po) y (second po) l)
				(const (doubles +double_0 +double_1 +double_0)) (n2d +skin_floor) +shape_used))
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
						(shape-pit (list (list x z) (list (+ x +double_1) z) (list (+ x +double_1) (+ z +double_1)) (list x (+ z +double_1)))))
					(:t (defq grain (if (board-used? board cell) +shape_used +shape_across) shut (map (# (if (shuts (wall-at walls cell %0)) +shape_dim +double_1)) (list +go_north +go_east +go_south +go_west))
							xs (list x (+ x e) (- (+ x +double_1) e) (+ x +double_1)) zs (list z (+ z e) (- (+ z +double_1) e) (+ z +double_1))
							light (lambda (i j)
								(cond
									((and (find i '(0 3)) (find j '(0 3))) (if (meets (+ cx (/ i 3)) (+ cz (/ j 3))) +shape_dim_post +double_1))
									((= i 0) (elem-get shut +go_west)) ((= i 3) (elem-get shut +go_east))
									((= j 0) (elem-get shut +go_north)) ((= j 3) (elem-get shut +go_south))
									(+double_1))))
						(each! (lambda () (defq j (!))
								(each! (lambda () (defq i (!))
										(shape-flat (elem-get xs i) (elem-get zs j) (elem-get xs (inc i)) (elem-get zs (inc j)) +double_0 (n2d +skin_floor) grain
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
				(shape-flat x0 z0 x1 z1 y0 (n2d +skin_ground) +shape_across +double_1 +double_1 +double_1 +double_1))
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
	(push out x floor z +double_0 +double_1 +double_0 east south (n2d ways)))

(defun shape-flake (x soon z u v high round big)
	; (shape-flake x soon z u v high round big)
	;a corner of a flake, (shape-flakes)
	(push out x soon z u v high round big +double_0))

(defun shape-flakes (board)
	; (shape-flakes board) -> floats
	;the snow of a level in a globe, ./flake_vertex.shader's, each flake a
	;square: where it lies, and with that how soon it is shaken up; which
	;corner, and how high it goes; how far round, and how big, all 0 to 1.
	;None lies over a pit, nor the hole
	(enum-bind +board board w h start hole)
	(defq on (board-on board) part (# (/ (n2d (random 1000)) (const (n2d 1000)))))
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
			(defq side (* u +shape_spill) at (if (< v +double_0) (neg +shape_spill) (+ long +shape_spill)) by (+ l side) on (+ (n2d from) at))
			(push out (if across on by) (const (n2d 0.004)) (if across by on) +double_0 +double_1 +double_0 side at long))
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
							(list (* k (reduce (# (+ %0 (first %1))) all +double_0)) (* k (reduce (# (+ %0 (second %1))) all +double_0)) (some gap? meets)))
						'((0 0) (1 0) (0 1) (1 1)))
					;how much of it has gone, at each half of a cell, by row
					gone (map (# (if %0 +double_1 +double_0)) (cat
						(list (third (first heaps)) (and (open? cell +go_north) (gap? (- cell w))) (third (second heaps)))
						(list (and (open? cell +go_west) (gap? (dec cell))) :nil (and (open? cell +go_east) (gap? (inc cell))))
						(list (third (third heaps)) (and (open? cell +go_south) (gap? (+ cell w))) (third (elem-get heaps 3)))))
					put (lambda ((px pz &optional fallen))
						(defq u (- px x) v (- pz z) at (lambda (i) (defq each_of (map (# (elem-get %0 i)) heaps))
								(bind '(a b c d) each_of)
								(+ (* (- +double_1 v) (+ a (* u (- b a)))) (* v (+ c (* u (- d c)))))))
						;what is on the edge of a cell is of this one
						(defq slope (if leans (slope-at w on (list (+ x (max +shape_within (min (- +double_1 +shape_within) u))) +double_0 (+ z (max +shape_within (min (- +double_1 +shape_within) v)))) world)))
						(shape-corner px (cond (slope (second slope)) (fallen (neg fallen)) ((neg (gone-at u v)))) pz (at 0) (at 1) ways))
					gone-at (lambda (u v)
						(defq i (min 1 (n2i (* u +double_2))) j (min 1 (n2i (* v +double_2))) fu (- (* u +double_2) (n2d i)) fv (- (* v +double_2) (n2d j)) k (+ i (* j 3)))
						(bind '(a b & c d) (slice gone k (+ k 5)))
						(+ (* (- +double_1 fv) (+ a (* fu (- b a)))) (* fv (+ c (* fu (- d c))))))
					quad (lambda (a b c d) (each put (list a b c a c d)))
					leans (play-slope on cell world) pieces (if leans +slope_pieces 2) size (recip (n2d pieces)))
				(cond
					((board-out? board cell world)
						;out from the edge of the hole, a ring at a time, each so far and with so much of it gone
						(defq ring (shape-ring (+ x +double_1/2) (+ z +double_1/2)) mid (list (+ x +double_1/2) (+ z +double_1/2))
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
	(defq a +double_0 b (n2d long) e +shape_eave_out k (recip (sqrt (+ (* e e) (* (- +shape_ridge +shape_eave) (- +shape_ridge +shape_eave))))) up (* e k) out_it (* (- +shape_ridge +shape_eave) k)
		at (lambda (s v y) (list (+ x (if east s (neg v))) y (+ z (if east v s)) +double_1))
		to_way (lambda (s v y) (if east (list s y v) (list (neg v) y s)))
		skin (n2d +skin_wall) grain (if east +shape_across +shape_along))
	(shape-quad (at a a +shape_ridge) (at a e +shape_eave) (at b e +shape_eave) (at b a +shape_ridge) (to_way a out_it up) skin grain)
	(shape-quad (at a (neg e) +shape_eave) (at a a +shape_ridge) (at b a +shape_ridge) (at b (neg e) +shape_eave) (to_way a (neg out_it) up) skin grain)
	(shape-quad (at b e +shape_eave) (at b (neg e) +shape_eave) (at b a +shape_ridge) (at b a +shape_ridge) (to_way +double_1 a a) skin grain)
	(shape-quad (at a (neg e) +shape_eave) (at a e +shape_eave) (at a a +shape_ridge) (at a a +shape_ridge) (to_way +double_-1 a a) skin grain))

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
								(shape-wall (if across (+ x +double_1/2) x) (if across z (+ z +double_1/2)) across (if (bits? val +side_steel) +skin_steel +skin_wall)))))
					(list +go_north +go_west) '(:t :nil)))
			'() 0 (* w h))
		(each (lambda (val)
				(when (and (/= val 0) (= val world))
					(defq x (n2d (% (!) w)) z (n2d (/ (!) w)) p +shape_post_half)
					(and (> (% (!) w) 0) (>= (!) w)
						(shape-box (- x p) (- z p) (+ x p) (+ z p) +double_0 +shape_post (n2d +skin_wall) +shape_across))))
			posts)
		(each (lambda ((there cell step long &ignore))
				(defq x (n2d (% cell w)) z (n2d (/ cell w)) east (= step 1))
				(if (= there world) (shape-roof (if east x (+ x +double_1/2)) (if east (+ z +double_1/2) z) east long)))
			(if (= world +side_both) '() (board-roofs board))))))

(defun bridge-rise (along long)
	; (bridge-rise along long) -> double
	;how high a bridge so long is that far along it: a ramp up, an arch, and a
	;ramp down
	(defq in (min along (- long along)) arch (- long (* +double_2 +shape_ramp)))
	(cond
		((<= in +double_0) +double_0)
		((< in +shape_ramp) (/ (* +shape_bridge in) +shape_ramp))
		(:t (+ +shape_bridge (* +shape_arch long (sin (/ (* +double_pi (- along +shape_ramp)) arch)))))))

(defun bridge-ride (along long)
	; (bridge-ride along long) -> double
	;how high what rolls on it is over the floor: on the higher of what is
	;just ahead of it and just behind
	(reduce (# (max %0 (bridge-rise (+ along %1) long))) (const (doubles (n2d -0.1) +double_0 (n2d 0.1))) +double_0))

(defun shape-chute (put back on lx lz)
	; (shape-chute put back on lx lz)
	;a cell of a chute, with so many of it behind and so many on, put as
	;(shape-slopes) has it: its floor, up to the top if it is the first and
	;down, and its arrows
	(defq long (n2d (+ back 1 on)) wide +slope_wall
		high (# (chute-high (+ (n2d back) %0 +double_1/2) long))
		normal (lambda (from to)
			(defq lean (/ (- (high from) (high to)) (- to from)) k (recip (sqrt (+ +double_1 (* lean lean)))))
			(list (* lx lean k) k (* lz lean k)))
		;a face from side to side, or an arm of an arrow, its foot and its tip
		;so far on
		face (lambda (t0 t1 from0 from1 deep up skin)
			(defq at (# (put %0 %1 (+ (high %1) up) +double_1)))
			(shape-quad (at t0 from0) (at t1 from1) (at t1 (+ from1 deep)) (at t0 (+ from0 deep)) (normal (max +double_-1/2 (min from0 from1)) (+ (max from0 from1) deep)) (n2d skin) +shape_used))
		top (if (= back 0) (- +chute_rise +double_1/2) +double_-1/2))
	(if (= back 0) (face (neg wide) wide +double_-1/2 +double_-1/2 +chute_rise +double_0 +skin_floor))
	(face (neg wide) wide top top (- +double_1/2 top) +double_0 +skin_floor)
	(each (lambda (from)
			(when (>= from top)
				(face (neg +chute_arrow) +double_0 from (+ from +chute_point) +chute_arm +chute_up +skin_gold)
				(face +double_0 +chute_arrow (+ from +chute_point) from +chute_arm +chute_up +skin_gold)))
		(const (doubles (n2d -0.45) (n2d -0.117) (n2d 0.216)))))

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
											(defq k (much t) lean (* k (const (/ +slope_high (* +double_2 +slope_wall)))) rise (* comes (slope-high +double_1 over)) s (recip (sqrt (+ +double_1 (* lean lean) (* rise rise)))))
											(cat (put t over (+ up (slope-high k over)) +double_1) (list (* (+ (* lx lean) (* ax rise)) s) s (* (+ (* lz lean) (* az rise)) s)))) at)
										(n2d skin) +shape_used)))
							(times (* +slope_pieces +slope_pieces)
								(defq size (const (recip (n2d +slope_pieces))) from (- (* (n2d (% (!) +slope_pieces)) size) +double_1/2) to (+ from size)
									near (* wall (- (* (n2d (/ (!) +slope_pieces)) size +double_2) +double_1)) far (+ near (* wall size +double_2)))
								(face +double_0 +skin_floor (list from near) (list to near) (list to far) (list from far)))
							(defq arm (lambda (t0 from0 t1 from1)
								(times +slope_arm_pieces
									(defq size (const (recip (n2d +slope_arm_pieces))) k (* (n2d (!)) size)
										ta (+ t0 (* (- t1 t0) k)) tb (+ ta (* (- t1 t0) size)) fa (+ from0 (* (- from1 from0) k)) fb (+ fa (* (- from1 from0) size)))
									(face +chute_up +skin_gold (list ta fa) (list tb fb) (list tb (+ fb +chute_arm)) (list ta (+ fa +chute_arm))))))
							(each (lambda (from)
									(arm (neg +chute_arrow) from +double_0 (+ from +chute_point))
									(arm +double_0 (+ from +chute_point) +chute_arrow from))
								(const (doubles (n2d -0.32) (n2d 0.05)))))
						(shape-chute put (slope-runs w on cell world (logand (+ way 2) 3)) (slope-runs w on cell world way) lx lz))))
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
						cx (+ (n2d (% cell w)) +double_1/2) cz (+ (n2d (/ cell w)) +double_1/2) none +double_0
						;a place and a way by how far along it, how far to its right,
						;and how high
						at (lambda (s v y) (list (+ cx (if east s (neg v))) (max none y) (+ cz (if east v s)) +double_1))
						to_way (lambda (s v y) (if east (list s y v) (list (neg v) y s)))
						;a piece of it, from there to there along and across, its top so
						;far over the bridge's and so thick
						piece (lambda (s0 s1 v0 v1 up thick skin grain ends)
							(defq y0 (+ (bridge-rise s0 long) up) y1 (+ (bridge-rise s1 long) up) l0 (- y0 thick) l1 (- y1 thick)
								slope (/ (- y1 y0) (- s1 s0)) k (recip (sqrt (+ +double_1 (* slope slope)))))
							(shape-quad (at s0 v0 y0) (at s0 v1 y0) (at s1 v1 y1) (at s1 v0 y1) (to_way (neg (* slope k)) none k) skin grain)
							(shape-quad (at s0 v1 l0) (at s1 v1 l1) (at s1 v1 y1) (at s0 v1 y0) (to_way none +double_1 none) skin grain)
							(shape-quad (at s1 v0 l1) (at s0 v0 l0) (at s0 v0 y0) (at s1 v0 y1) (to_way none +double_-1 none) skin grain)
							(when ends
								(shape-quad (at s1 v1 l1) (at s1 v0 l1) (at s1 v0 y1) (at s1 v1 y1) (to_way +double_1 none none) skin grain)
								(shape-quad (at s0 v0 l0) (at s0 v1 l0) (at s0 v1 y0) (at s0 v0 y0) (to_way +double_-1 none none) skin grain))))
					(times (* 8 (n2i long))
						(defq s (* (n2d (!)) +shape_plank) gap (* (- +shape_plank +shape_plank_wide) +double_1/2)
							;a tone of its own, and which way its grain runs
							tone (+ (/ (n2d (% (* (+ (!) cell) 37) 53)) (const (n2d 54))) (if east none +double_1)))
						(piece (+ s gap) (- (+ s +shape_plank) gap) (neg +shape_plank_long) +shape_plank_long none +shape_plank_thick (n2d +skin_wall) tone :t)
						(piece s (+ s +shape_plank) +shape_board +shape_board_out +shape_board_up +shape_board_high (n2d +skin_steel) (n2d count) :nil)
						(piece s (+ s +shape_plank) (neg +shape_board_out) (neg +shape_board) +shape_board_up +shape_board_high (n2d +skin_steel) (n2d count) :nil))
					;a post at each of its corners
					(each (lambda (s)
							(each (lambda (v)
									(bind '(x & z &ignore) (at s v none))
									(defq p (const (n2d 0.03)))
									(shape-box (- x p) (- z p) (+ x p) (+ z p) none +double_1/5 (n2d +skin_gold) none))
								(list +shape_board_out (neg +shape_board_out))))
						(list none long))))
			(elem-get board +board_items)))))

(defun shape-weak ()
	; (shape-weak) -> floats
	;a weak wall along x, by the middle of its foot: three boards with the
	;light let through between them
	(shape-out (lambda ()
		(defq long (- +double_1/2 +shape_post_half) t (* +wall_half (const (n2d 0.7))) step (/ (* +double_2 long) +double_3) gap (const (n2d 0.018)))
		(times 3
			(defq x (+ (neg long) (* (n2d (!)) step)))
			(shape-box (+ x gap) (neg t) (- (+ x step) gap) t +double_0 (* +shape_wall (const (n2d 0.86))) (n2d +skin_wall) +shape_along)))))

(defun shape-gate ()
	; (shape-gate) -> floats
	;a gate along x, by the middle of its foot, a little thicker than a wall,
	;its ends in its posts as a wall's are
	(shape-out (lambda ()
		(defq long +double_1/2 t (* +wall_half (const (n2d 1.25))))
		(shape-box (neg long) (neg t) long t +double_0 (* +shape_wall (const (n2d 0.96))) (n2d +skin_steel) +shape_across))))

(defun shape-bat ()
	; (shape-bat) -> floats
	;a flipper's bat along x, the middle of what it turns on at 0 0, round at
	;both ends and thinner at its far one, the edge of its top taken off
	(shape-out (lambda ()
		(defq k (const (sqrt +double_1/2)) skin (n2d +skin_floor) one +double_1 y (const (n2d 0.16)) top (const (n2d 0.22)) in (const (n2d 0.035))
			half (/ +shape_round 2)
			;a point round its edge, half of them round the one end, so far in
			point (lambda (i off)
				(defq far (<= i half) a (- (/ (* +double_2pi (n2d (if far i (dec i)))) (n2d +shape_round)) +double_hpi) r (- (if far +bat_tip +bat_foot) off))
				(list (+ (* r (cos a)) (if far +bat_long +double_0)) (* r (sin a)) (cos a) (sin a))))
		(each! (lambda ()
				(defq i (!) j (% (inc i) (+ +shape_round 2)))
				(bind '(ax az nx nz) (point i +double_0))
				(bind '(bx bz mx mz) (point j +double_0))
				(bind '(cx cz &ignore) (point i in))
				(bind '(dx dz &ignore) (point j in))
				(defq x (* (+ nx mx) +double_1/2) z (* (+ nz mz) +double_1/2))
				(shape-quad (list bx +double_0 bz one) (list ax +double_0 az one) (list ax y az one) (list bx y bz one) (list x +double_0 z) skin one)
				(shape-quad (list bx y bz one) (list ax y az one) (list cx top cz one) (list dx top dz one) (list (* x k) k (* z k)) skin one)
				(shape-quad (list +double_0 top +double_0 one) (list +double_0 top +double_0 one) (list dx top dz one) (list cx top cz one)
					(const (doubles +double_0 +double_1 +double_0)) skin one))
			'() 0 (+ +shape_round 2)))))

(defun shape-jaw ()
	; (shape-jaw) -> floats
	;a crusher's jaw, its face along x at z 0 and the rest of it behind
	(shape-out (lambda ()
		(shape-box (neg +jaw_half) +double_0 +jaw_half +jaw_thick (const (n2d 0.02)) +jaw_high (n2d +skin_steel) +shape_across))))

(defun shape-ram ()
	; (shape-ram) -> floats
	;what pushes a jaw, 1 long from z 0, to be made as long as it is out
	(shape-out (lambda ()
		(each (# (shape-box (- %0 +ram_half) +double_0 (+ %0 +ram_half) +double_1 +double_1/10 (const (n2d 0.24)) (n2d +skin_steel) +shape_across))
			(const (doubles (n2d -0.11) (n2d 0.11)))))))

(defun shape-plate ()
	; (shape-plate) -> floats
	;the plate a crusher shuts over, from the one wall to the other along z
	(shape-out (lambda ()
		(shape-box (neg +jaw_half) (neg (const (n2d 0.44))) +jaw_half (const (n2d 0.44)) +double_0 (const (n2d 0.014)) (n2d +skin_steel) +shape_across))))

(defun shape-ray ()
	; (shape-ray) -> floats
	;a beam along x, 1 each way from its middle, to be made as thin as it is
	(shape-out (lambda ()
		(shape-box +double_-1 +double_-1 +double_1 +double_1 +double_-1 +double_1 (n2d +skin_steel) +shape_across))))

(defun shape-emitters ()
	; (shape-emitters) -> floats
	;what a laser's beams come out of and go to, one in each corner of its cell
	(shape-out (lambda ()
		(each (lambda ((x z))
				(defq cx (* x +ray_corner) cz (* z +ray_corner))
				(shape-box (- cx +ray_post) (- cz +ray_post) (+ cx +ray_post) (+ cz +ray_post) +double_0 (const (n2d 0.3)) (n2d +skin_steel) +shape_across))
			(list (list +double_-1 +double_-1) (list +double_1 +double_-1) (list +double_-1 +double_1) (list +double_1 +double_1))))))

(defun shape-puck ()
	; (shape-puck) -> floats
	;a disc 1 in radius, its foot at 0 and its top at 1, its edge taken off,
	;what a thing of a level stands on or is; its edge is lit as a rounder one
	;than it is, so it is not (shape-turned)'s
	(shape-out (lambda ()
		(defq r (const (n2d 0.93)) y (const (n2d 0.75)) k (const (sqrt +double_1/2)) skin (n2d +skin_floor) one +double_1)
		(each! (lambda ()
				(defq a (/ (* +double_2pi (n2d (!))) (n2d +shape_round)) b (/ (* +double_2pi (n2d (inc (!)))) (n2d +shape_round))
					ca (cos a) sa (sin a) cb (cos b) sb (sin b) cm (cos (* (+ a b) +double_1/2)) sm (sin (* (+ a b) +double_1/2)))
				(shape-quad (list cb +double_0 sb one) (list ca +double_0 sa one) (list ca y sa one) (list cb y sb one) (list cm +double_0 sm) skin one)
				(shape-quad (list cb y sb one) (list ca y sa one) (list (* ca r) one (* sa r) one) (list (* cb r) one (* sb r) one) (list (* cm k) k (* sm k)) skin one)
				(shape-quad (list +double_0 one +double_0 one) (list +double_0 one +double_0 one) (list (* cb r) one (* sb r) one) (list (* ca r) one (* sa r) one)
					(const (doubles +double_0 +double_1 +double_0)) skin one))
			'() 0 +shape_round))))

(defun shape-ball ()
	; (shape-ball) -> floats
	;a ball 1 in radius, lib/gpu/shapes.inc's (globe-verts), each vertex its
	;own normal
	(defq from (nums-convert (globe-verts 64 32) (doubles)) out (cap (* (/ (length from) 5) 9) (doubles)) one +double_1 none +double_0)
	(each! (lambda ()
			(defq i (* (!) 5) x (elem-get from i) y (elem-get from (inc i)) z (elem-get from (+ i 2)))
			(push out x y z x y z none one none))
		'() 0 (/ (length from) 5))
	(nums-convert out (floats)))

;module
(export-symbols '(*shape_square* +shape_spill shape-spilt shape-spill shape-chute shape-slopes shape-flake +shape_flakes shape-flakes shape-ray shape-emitters shape-jaw shape-ram shape-plate shape-bat shape-water +shape_wall shape-floor +shape_ridge board-roofs shape-walls shape-bridges bridge-rise bridge-ride shape-weak shape-gate shape-foot shape-lid shape-puck shape-ball))
(env-pop)
