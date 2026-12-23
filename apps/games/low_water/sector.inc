;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a sector made from its map, from Anthony Green's game.lisp. A
; map is a str a row, each character a tile 3 m square, the first row at
; z 0 and each next 3 m down minus z:
;
;	#	a wall				%	a parapet, chest high
;	1 2 3	a stair, 0.4 m a step	B	a crate
;	G	the gate			P	the control that opens it
;	Q	the same, up on a walkway	S	where the runner starts
;	X	the exit hatch			Y	the same, up on a walkway
;	~	a pool				w	one a skitter waits in
;	+	the lit way			K	a breaker, the first the first
;	L	a lock chamber's floor		V v	its valve, outside it or in it
;	D	the lock's gate			T	a crew log
;	$	a salvage cache			R	the maintenance rig
;	c a	a crawler, or one waiting	d	a skitter
;	s W e f	sentinel, warden, eel, drone	r q	a crawler, a skitter, held back
;
; A sector is an env. It is never changed by a game of it: a game copies
; the machines it starts with.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./space.inc")
(import "./state.inc")

;the sector's looks, a row of the shader's table of colours each
(enums +theme 0
	(enum lock filter surge control plain tidal storm core))

;module
(env-push)

;a tile, a room's height, a crawlway's most, a stair's step, a walkway's
;height, and an env's buckets
(defq +tile +double_3 +room_height (dbl 3.2) +stair (dbl 0.4) +walkway (dbl 1.2) +sector_buckets 37
	;what the walls of each theme are made of
	+theme_walls (list quote (list +mat_gunmetal +mat_wall_filter +mat_wall_surge +mat_wall_control
		+mat_gunmetal +mat_tidal_concrete +mat_wall +mat_core_panel)))

(defun tile-point (column row)
	; (tile-point column row) -> (x z)
	;the middle of a tile
	(list (* +tile (n2d column)) (* (neg +tile) (n2d row))))

(defun slab (x z height mat)
	; (slab x z height mat) -> box
	;a tile's box, up from the floor
	(box-make x (* height +double_1/2) z +tile height +tile mat))

(defun plate (x y z mat)
	; (plate x y z mat) -> box
	;a tile's thin sheet, a pool, a lock's floor
	(box-make x y z +tile (dbl 0.02) +tile mat))

(defun locker-walls (x z)
	; (locker-walls x z) -> (box box)
	;the crew lockers by the west wall of a tile: the row that stands, and
	;the one tipped over in front of it
	(list (box-make (- x (dbl 1.275)) (dbl 0.95) z (dbl 0.45) (dbl 1.9) (dbl 4.5) +mat_hidden)
		(box-make x (dbl 0.25) (- z (dbl 0.9)) (dbl 1.9) +double_1/2 (dbl 0.9) +mat_hidden)))

(defun wall-runs (line z mat walls)
	; (wall-runs line z mat walls)
	;a row's walls, each run of them the one box
	(defq from :nil)
	(each (lambda (tile)
			(cond
				((eql tile "#") (unless from (setq from (!))))
				(from
					(push walls (box-make (* +tile +double_1/2 (n2d (+ from (dec (!))))) (* +room_height +double_1/2) z
						(* +tile (n2d (- (!) from))) +room_height +tile mat))
					(setq from :nil))))
		(cat line " ")))

(defun tile-machine (tile x z at)
	; (tile-machine tile x z at) -> :nil | machine
	;the machine that stands on a tile, at the tile's column and row added,
	;which sets how it weaves apart from the others
	(defq phase (n2d at))
	(case tile
		("c" (machine-make :crawler x z :health 4 :phase (* (dbl 0.9) phase)))
		("a" (machine-make :crawler x z :health 4 :phase (* (dbl 0.9) phase) :delay +double_3))
		("d" (machine-make :skitter x z :health 1 :phase (* (dbl 1.3) phase)))
		;one waiting in its pool till the bed has drained
		("w" (machine-make :skitter x z :health 1 :phase (* (dbl 1.7) phase)
				:delay (+ (dbl 2.5) (* (dbl 0.35) (n2d (% at 4))))))
		("s" (machine-make :sentinel x z :health 6 :phase (* (dbl 1.1) phase) :attack_time (dbl 0.4)))
		("W" (machine-make :warden x z :health 8 :phase (* (dbl 0.7) phase) :yaw +double_pi))
		("e" (machine-make :eel x z :phase (* (dbl 1.9) phase)))
		("f" (machine-make :drone x z :health 2 :phase (* (dbl 2.3) phase) :lift (dbl 2.4)))
		("R" (machine-make :rig x z :health 18 :cores '(6 6 6) :yaw +double_pi :attack_time (dbl 6)))
		(:t :nil)))

(defun tile-reserve (tile x z at)
	; (tile-reserve tile x z at) -> :nil | machine
	;one held back till the last stand of a sector
	(case tile
		("r" (machine-make :crawler x z :health 4))
		("q" (machine-make :skitter x z :health 1 :phase (* (dbl 1.3) (n2d at))))
		(:t :nil)))

(defun lock-floor (tiles)
	; (lock-floor (box ...)) -> (box)
	;a chamber's floor, the one box of all its tiles
	(if (empty? tiles) tiles
		(list (list (reduce (const nums-min) (map (const first) tiles))
			(reduce (const nums-max) (map (const second) tiles)) +mat_flood))))

(defun ceiling-map (tiles raised)
	; (ceiling-map tiles ((column row columns rows height) ...)) -> (doubles ...)
	;the ceiling over each tile, a row at a time, 0 where it is a wall: the
	;room's height, raised or lowered over a run of tiles
	(defq grid (map (lambda (line)
			(reduce (# (push %0 (if (find %1 "#%G") +double_0 +room_height))) line (doubles))) tiles))
	(each (lambda ((column row columns rows height))
			(each! (lambda (line)
					(each! (lambda (was) (if (> was +double_0) (elem-set line (!) (n2d height))))
						(list line) column (+ column columns)))
				(list grid) row (+ row rows)))
		raised)
	grid)

(defun route-points (route)
	; (route-points ((column row [:use]) ...)) -> ((x z [:use]) ...)
	(map (lambda ((column row &rest use)) (cat (tile-point column row) use)) route))

(defun sector-make (record)
	; (sector-make (label objective approach prompt tiles panel_route exit_route
	;	[:theme n] [:ceilings raised] [:pieces pieces] [:log lines])) -> sector
	(bind '(label objective approach prompt tiles panel_route exit_route &rest more) record)
	(defq more (apply (const pmap) (cat more)) theme (pfind more :theme) pieces (ifn (pfind more :pieces) '())
		columns (length (first tiles)) rows (length tiles) wall_mat (elem-get +theme_walls theme)
		walls (list) water (list) markers (list) fittings (list) machines (list) reserves (list)
		breakers (list) locks (list) lock_doors (list) caches (list)
		gate :nil start :nil panel :nil exit :nil valve :nil terminal :nil)
	(each (lambda (line)
			(defq row (!))
			(wall-runs line (second (tile-point 0 row)) wall_mat walls)
			(each (lambda (tile)
					(defq column (!) at (+ row column) point (tile-point column row) x (first point) z (second point))
					(case tile
						("%" (push walls (slab x z +walkway +mat_parapet)))
						(("1" "2" "3") (push walls (slab x z (* +stair (n2d (str-to-num tile))) +mat_walkway)))
						("G" (setq gate (slab x z +room_height +mat_hazard)))
						("B" (push walls (box-make x (dbl 0.6) z (dbl 1.9) +walkway (dbl 1.6) +mat_olive)))
						(("~" "w") (push water (plate x (dbl 0.01) z +mat_water)))
						("+" (push markers (box-make x (dbl 0.029) z (dbl 0.26) (dbl 0.02) (dbl 0.63) +mat_amber_light))
							(if (= (% row 2) 0)
								(push fittings (box-make x (dbl 2.96) z (dbl 2.1) (dbl 0.13) (dbl 0.2)
									(if (= theme +theme_surge) +mat_orange_light +mat_green_light)))))
						(("L" "v") (push locks (plate x +double_0 z +mat_flood)))
						("D" (push lock_doors (slab x z (dbl 1.4) +mat_hazard)))
						(("Q" "Y") (push walls (slab x z +walkway +mat_walkway)))
						("R" (push walls (box-make x (dbl 1.3) z (dbl 2.5) (dbl 2.6) (dbl 2.5) +mat_hidden)))
						(:t :nil))
					(case tile
						("S" (setq start point))
						(("P" "Q") (setq panel point))
						(("X" "Y") (setq exit point))
						(("V" "v") (setq valve point))
						("T" (setq terminal point))
						("$" (push caches point))
						("K" (push breakers point))
						(:t :nil))
					(if (defq m (tile-machine tile x z at)) (push machines m))
					(if (defq m (tile-reserve tile x z at)) (push reserves m)))
				line))
		tiles)
	(each (lambda ((kind &rest place))
			(if (eql kind :lockers) (setq walls (cat walls (apply (const locker-walls) (apply (const tile-point) place))))))
		pieces)
	(def (defq s (env +sector_buckets)) :label label :objective objective :approach approach
		:prompt (cat "E  " prompt) :theme theme :log (pfind more :log)
		:walls walls :gate gate :water water :markers markers :fittings fittings
		:floor (box-make (* +tile +double_1/2 (n2d (dec columns))) (dbl -0.1) (* +tile +double_-1/2 (n2d (dec rows)))
			(* +tile (n2d columns)) (dbl 0.2) (* +tile (n2d rows)) +mat_floor)
		:start start :panel panel :exit exit :valve valve :terminal terminal
		:machines machines :reserves reserves :breakers breakers :caches caches
		:locks (lock-floor locks) :lock_doors lock_doors
		:panel_route (route-points panel_route) :exit_route (route-points exit_route)
		:ceilings (if (defq raised (pfind more :ceilings)) (ceiling-map tiles raised))
		:pieces (map (lambda ((kind &rest place)) (cat (list kind) (if (nempty? place) (apply (const tile-point) place) '())))
			pieces))
	s)

(defun lock-sector-make ()
	; (lock-sector-make) -> sector
	;the first sector of all, the service lock, 8 m by 10, built by hand
	(defq wall (lambda (x z width depth)
		(box-make x (dbl 1.5) z width +double_3 depth +mat_wall)))
	(def (defq s (env +sector_buckets)) :label "SERVICE LOCK" :objective "DRAIN THE INTAKE"
		:approach "REACH THE SERVICE BULKHEAD" :prompt "E  CYCLE FLOODGATE" :theme +theme_lock
		:walls (list (wall +double_0 (dbl -5) (dbl 0.4) (dbl 10)) (wall (dbl 8) (dbl -5) (dbl 0.4) (dbl 10))
			(wall +double_4 +double_0 (dbl 8) (dbl 0.4)) (wall +double_4 (dbl -10) (dbl 8) (dbl 0.4))
			(wall (dbl 1.35) (dbl -4) (dbl 2.7) (dbl 0.45)) (wall (dbl 6.65) (dbl -4) (dbl 2.7) (dbl 0.45))
			(box-make +double_2 (dbl 0.7) (dbl -6.5) (dbl 1.3) (dbl 1.4) (dbl 1.3) +mat_olive))
		:gate (box-make +double_4 (dbl 1.5) (dbl -4) (dbl 2.6) +double_3 (dbl 0.45) +mat_hazard)
		:floor (box-make +double_4 (dbl -0.1) (dbl -5) (dbl 8) (dbl 0.2) (dbl 10) +mat_floor)
		:water (list (box-make +double_4 (dbl 0.012) (dbl -7) (dbl 7.58) (dbl 0.018) (dbl 5.55) +mat_water))
		:markers (map! (lambda () (box-make +double_4 (dbl 0.025) (n2d (!)) (dbl 0.14) (dbl 0.02) (dbl 0.42) +mat_amber_light))
			'() -1 -10)
		:start (list +double_4 +double_-1) :panel (list (dbl 3.1) (dbl -3.73)) :exit (list +double_4 (dbl -9.73))
		:machines (list (machine-make :crawler (dbl 5.6) (dbl -8.1))
			(machine-make :sentinel (dbl 6.5) (dbl -9) :health 5 :attack_time (dbl 0.4)))
		:fittings '() :reserves '() :breakers '() :caches '() :locks '() :lock_doors '() :pieces '()
		:panel_route '() :exit_route '())
	s)

(defun sector-ceiling (s x z)
	; (sector-ceiling s x z) -> :nil | height
	;the ceiling over a place, :nil in a wall, or in a sector whose ceiling
	;is all the one height, its walls'
	(when (defq grid (get :ceilings s))
		(defq row (n2i (floor (+ (/ z (neg +tile)) +double_1/2))) column (n2i (floor (+ (/ x +tile) +double_1/2))))
		(and (< -1 row (length grid)) (< -1 column (length (first grid)))
			(> (defq height (elem-get (elem-get grid row) column)) +double_0) height)))

(defun sector-piece (s kind)
	; (sector-piece s kind) -> :nil | (kind [x z])
	;a set piece of its own a sector has: :burst_main :sluice_wheel
	;:tide_line or :lockers
	(some (# (if (eql (first %0) kind) %0)) (get :pieces s)))

(defun sector-sky? (s)
	; (sector-sky? s) -> :nil | :t
	;is it out on the crest, with no ceiling
	(= (get :theme s) +theme_storm))

(defun sector-hatch (s kind)
	; (sector-hatch s :exit | :start) -> (x z nx nz)
	;where a hatch is on the wall nearest the sector's exit or its start,
	;and the way out of that wall into the room
	(defq key (if (eql kind :exit) :exit_hatch :start_hatch))
	(unless (get key s)
		(bind '(x z) (get kind s))
		(defq walls (filter (# (>= (- (box-top %0) (second (first %0))) +double_2)) (get :walls s))
			from (doubles x +double_1 z) best :nil)
		(each (lambda ((dx dz))
				(defq way (doubles dx +double_0 dz) d (reduce (lambda (d wall)
					(ifn (box-ray from way wall d) d)) walls +double_4))
				(and (< d +double_4) (or (not best) (< d (first best))) (setq best (list d dx dz))))
			(const (list quote (list (list +double_0 +double_1) (list +double_0 +double_-1)
				(list +double_1 +double_0) (list +double_-1 +double_0)))))
		(bind '(d dx dz) best)
		(def s key (list (+ x (* dx d)) (+ z (* dz d)) (neg dx) (neg dz))))
	(get key s))

;module
(export-symbols '(sector-make lock-sector-make sector-ceiling sector-piece sector-sky? sector-hatch))
(env-pop)
