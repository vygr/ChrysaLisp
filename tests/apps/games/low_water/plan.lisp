(import "apps/games/low_water/plan.inc")
(import "apps/games/low_water/fetch.inc")
(import "./rooms.inc")

(report-header "Low Water: a sector read out of its text, and laid out")

(defq tl_sector (first tl_sectors))
(assert-eq "a sector read, and none of a function, a map uneven or one cut short" 1 (length tl_sectors))
(assert-list-eq "its words, a quote in them" '("TEST ROOM" "FIND THE VALVE" "LEAVE BY THE HATCH" "TURN THE \qVALVE\q")
	(slice tl_sector +sector_label +sector_rows))
(assert-list-eq "its theme, its rows and its log" '(2 8 "ONE." "TWO.")
	(cat (list (elem-get tl_sector +sector_theme) (length (elem-get tl_sector +sector_rows))) (elem-get tl_sector +sector_log)))
(assert-true "found by its name" (source-find tl_sectors "TEST ROOM"))
(assert-eq "one there is not" :nil (source-find tl_sectors "NO ROOM"))
(assert-eq "a form that never ends" :nil (source-form "(a (b)" 0))
(assert-eq "text of nothing" 0 (length (source-sectors "")))

(assert-list-eq "where the start, the control, the hatch and the gate are" '((1 6) (5 4) (1 1) (3 3))
	(slice tl_plan +plan_start +plan_terminal))
(assert-list-eq "its pools and its crates" '(((3 1)) ((2 5)))
	(list (elem-get tl_plan +plan_pools) (elem-get tl_plan +plan_crates)))
(assert-list-eq "the floor of the stairs, and a wall's" '(400 800 1200 -1000)
	(map (lambda ((c r)) (n2i (floor (+ (* (plan-floor tl_plan c r) 1000d) 0.5d))))
		'((3 5) (4 5) (5 5) (0 0))))
(assert-true "off the map is solid" (and (plan-solid? tl_plan -1 2) (plan-solid? tl_plan 2 99)))
(assert-true "the ceilings, high, low and the usual" (and (> (plan-ceil tl_plan 6 2) 5d)
	(< (plan-ceil tl_plan 2 6) 2.5d) (< (abs (- (plan-ceil tl_plan 4 4) +wall_high)) 0.001d)))
(assert-list-eq "a place is on the tile whose middle it is" '(4 6) (apply plan-tile (plan-at 4 6)))
(assert-true "each place within ten metres of a lamp, and none on the gate"
	(progn
		(defq far 0d)
		(plan-each tl_plan (lambda (c r)
			(setq far (max far (reduce (# (min %0 (sqrt (vec-sdist (doubles (n2d (first %1)) (n2d (second %1)) 0d)
				(doubles (n2d c) (n2d r) 0d))))) (elem-get tl_plan +plan_lamps) 100d)))))
		(and (< (* far +tile) 10d) (notany (# (eql (str %0) "(3 3)")) (elem-get tl_plan +plan_lamps)))))
(assert-eq "a file is kept under downloads, by its commit" "downloads/low_water/raw.githubusercontent.com/atgreen/low-water/"
	(slice (fetch-path +fetch_game) 0 64))

;every sector of the real file, where it has been fetched
(when (fetch-kept? +fetch_game)
	(defq all (source-sectors (load (fetch-path +fetch_game))))
	(assert-eq "the sectors of the game that are maps" 20 (length all))
	(assert-true "each has a start, a control, a hatch and a gate" (every (lambda (sector)
			(some! (const identity) (list (plan-make sector)) :t +plan_start +plan_terminal)) all)))
