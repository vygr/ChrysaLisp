;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A sector laid out: what its map, source.inc, says of each tile, in
; metres, for what draws it, bake.inc, and what walks it, walk.inc.
;
; A tile is three metres across. Its column goes along x and its row along
; minus z, and y is up. It has a floor and a ceiling, each a height, or it
; is solid. What stands on a tile, a crate, a control, the gate, is a
; place of it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "./source.inc")

;a plan: how many columns and rows, the floor and the ceiling of each
;tile, row by row, a solid one's floor under 0; the tiles that have
;something, each (column row), the pools, crates and lamps lists of them;
;and the sector's words and theme, as it was read
(enums +plan 0
	(enum columns rows floors ceils start panel exit gate terminal pools crates lamps sector))

(defq +tile 3d +tile_half 1.5d
	;the floor of a solid tile, how high a wall is, and a step up that is
	;taken, and of a crate its size, half across and deep, and its height
	+plan_solid -1d +wall_high 3.2d +step_high 0.45d
	+crate_wide 0.95d +crate_deep 0.8d +crate_high 1.2d
	;the four ways from a tile to the next, (column row)
	+ways ''((1 0) (-1 0) (0 1) (0 -1)))

;module
(env-push)

;how high a stair goes for each of its number, a control's or a hatch's own
;walkway, how near two lamps may be, and how far a lamp hangs under the
;ceiling and over the floor at most
(defq +plan_stair 0.4d +plan_walkway 1.2d +lamp_apart 7d +plan_hangs 0.25d +plan_lamp_high 3.4d)

(defun plan-at (column row)
	; (plan-at column row) -> (x z)
	;the middle of a tile
	(list (* (n2d column) +tile) (neg (* (n2d row) +tile))))

(defun plan-tile (x z)
	; (plan-tile x z) -> (column row)
	;the tile a place is on
	(list (n2i (floor (/ (+ x +tile_half) +tile))) (n2i (floor (/ (- +tile_half z) +tile)))))

(defun plan-floor (plan column row)
	; (plan-floor plan column row) -> double
	;the floor of a tile, +plan_solid if it is solid or there is none
	(enum-bind +plan plan columns rows floors)
	(if (and (< -1 column columns) (< -1 row rows)) (elem-get floors (+ (* row columns) column)) +plan_solid))

(defun plan-ceil (plan column row)
	; (plan-ceil plan column row) -> double
	;the ceiling of a tile that is not solid
	(elem-get (elem-get plan +plan_ceils) (+ (* row (elem-get plan +plan_columns)) column)))

(defun plan-solid? (plan column row)
	; (plan-solid? plan column row) -> :t | :nil
	(< (plan-floor plan column row) 0d))

(defun plan-each (plan fnc)
	; (plan-each plan fnc)
	;(fnc column row) of every tile that is not solid
	(enum-bind +plan plan columns floors)
	(each (lambda (tile_floor)
			(if (>= tile_floor 0d) (fnc (% (!) columns) (/ (!) columns))))
		floors))

(defun plan-height (letter)
	; (plan-height letter) -> double
	;the floor a tile's letter gives it. What moves is not read yet, its
	;tile is only floor
	(cond
		((find letter "#%") +plan_solid)
		((defq stair (find letter "0123")) (* (n2d stair) +plan_stair))
		((find letter "QY") +plan_walkway)
		(0d)))

(defun plan-ceils (sector floors columns)
	; (plan-ceils sector floors columns) -> doubles
	;the ceiling of each tile, the usual but where the sector says another
	(defq out (fill (doubles) (length floors) +wall_high))
	(each (lambda (region)
			(bind '(column row wide deep high) region)
			(each! (lambda ()
					(defq r (!))
					(each! (lambda ()
							(defq at (+ (* r columns) (!)))
							(if (< -1 at (length out)) (elem-set out at high)))
						'() (n2i column) (n2i (+ column wide))))
				'() (n2i row) (n2i (+ row deep))))
		(elem-get sector +sector_ceilings))
	out)

(defun plan-lit (plan)
	; (plan-lit plan) -> ((column row) ...)
	;the tiles lamps hang over: each in turn that is open, no nearer to one
	;before it than +lamp_apart, nor over the gate or what stands
	(enum-bind +plan plan gate crates)
	(defq out (list))
	(plan-each plan (lambda (column row)
		(defq tile (list column row))
		(and (nql (str tile) (str gate)) (notany (# (eql (str %0) (str tile))) crates)
			(every (lambda ((c r))
					(defq dx (* (n2d (- c column)) +tile) dz (* (n2d (- r row)) +tile))
					(>= (sqrt (+ (* dx dx) (* dz dz))) +lamp_apart))
				out)
			(push out tile))))
	out)

(defun plan-make (sector)
	; (plan-make sector) -> plan
	(defq rows (elem-get sector +sector_rows) columns (length (first rows)) tiles (apply (const cat) (cat rows '("")))
		floors (apply (const doubles) (map (const plan-height) tiles))
		all-of (lambda (letters)
			(reduce (lambda (out letter) (if (find letter letters) (push out (list (% (!) columns) (/ (!) columns))) out)) tiles (list)))
		plan (list columns (length rows) floors (plan-ceils sector floors columns)
			(first (all-of "S")) (first (all-of "PQ")) (first (all-of "XY")) (first (all-of "G")) (first (all-of "T"))
			(all-of "~w") (all-of "B") (list) sector))
	(elem-set plan +plan_lamps (plan-lit plan))
	plan)

(defun plan-lamp-at (plan tile)
	; (plan-lamp-at plan (column row)) -> doubles
	;where the light of a lamp is, hung from its ceiling, or on a cable
	(bind '(column row) tile)
	(bind '(x z) (plan-at column row))
	(doubles x (min (+ (plan-floor plan column row) +plan_lamp_high) (- (plan-ceil plan column row) +plan_hangs)) z))

(defun plan-wall (plan tile)
	; (plan-wall plan (column row)) -> (dx dz)
	;the way from a tile to a wall beside it, for what is stood against one,
	;the first of the four ways there is
	(bind '(column row) tile)
	(bind '(dc dr) (ifn (some (lambda (way)
			(bind '(c r) way)
			(if (plan-solid? plan (+ column c) (+ row r)) way)) +ways) (first +ways)))
	(list (n2d dc) (n2d (neg dr))))

;module
(export-symbols '(plan-at plan-tile plan-floor plan-ceil plan-solid? plan-each plan-make plan-lamp-at plan-wall))
(env-pop)
