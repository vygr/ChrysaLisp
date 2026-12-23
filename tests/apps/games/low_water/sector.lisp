;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/sector.inc")

(report-header "Low Water: a sector made from its map")

(defq s (sector-make '("TEST" "OBJECTIVE" "APPROACH" "OPEN IT"
	("#######"
	"#X  K~#"
	"#c  K+#"
	"###G###"
	"#PVLL3#"
	"#STLL$#"
	"#######")
	((1 5) (1 4 :use)) ((1 1))
	:theme 2 :ceilings ((1 1 2 2 6.0)) :pieces ((:tide_line) (:lockers 1 4)) :log ("A" "B")))
	walls (get :walls s))

(defun at? (column row point)
	; (at? column row point) -> :nil | :t
	;is a point the middle of a tile
	(and (= (first point) (n2d (* 3 column))) (= (second point) (n2d (* -3 row)))))

(test-cases
	(get :prompt s) "E  OPEN IT"
	(get :log s) '("A" "B")
	(length (get :machines s)) 1
	(length (get :breakers s)) 2
	(length (get :caches s)) 1
	(length (get :water s)) 1
	(length (get :markers s)) 1
	(length (get :fittings s)) 1
	(length (get :reserves s)) 0)
(assert-true "the exit" (at? 1 1 (get :exit s)))
(assert-true "the start" (at? 1 5 (get :start s)))
(assert-true "the control" (at? 1 4 (get :panel s)))
(assert-true "the valve" (at? 2 4 (get :valve s)))
(assert-true "the crew log" (at? 2 5 (get :terminal s)))
(assert-true "the breakers in the map's order" (and (at? 4 1 (first (get :breakers s))) (at? 4 2 (second (get :breakers s)))))
(assert-eq "a route keeps what is worked" :use (last (last (get :panel_route s))))

;the walls: the top and the bottom one box each, two sides a row of four
;rows, two of the gate's row, a stair and the lockers' two
(assert-eq "runs of wall are a box each" 15 (length walls))
(assert-true "the top one is as long as the map"
	(some (# (and (= (first (first %0)) (dbl -1.5)) (= (first (second %0)) (dbl 19.5)) (= (third (second %0)) (dbl 1.5)))) walls))
(assert-true "a stair of three steps" (some (# (= (box-top %0) (* +double_3 (dbl 0.4)))) walls))
(assert-eq "a lock's floor is the one box" 1 (length (get :locks s)))
(assert-true "of all its tiles" (and (box-over? (dbl 9) (dbl -12) +double_0 (first (get :locks s)))
	(box-over? (dbl 12) (dbl -15) +double_0 (first (get :locks s)))
	(not (box-over? (dbl 6) (dbl -12) +double_0 (first (get :locks s))))))

;the ceiling, raised over two tiles by two
(test-cases
	(sector-ceiling s (dbl 3) (dbl -3)) (dbl 6)
	(sector-ceiling s (dbl 9) (dbl -3)) (dbl 3.2)
	(sector-ceiling s +double_0 (dbl -3)) :nil
	(sector-ceiling s (dbl 300) (dbl -3)) :nil
	(sector-ceiling (lock-sector-make) +double_4 (dbl -5)) :nil)

(assert-eq "a set piece is found" :tide_line (first (sector-piece s :tide_line)))
(assert-true "where it is" (at? 1 4 (rest (sector-piece s :lockers))))
(assert-eq "one it has not is not" :nil (sector-piece s :burst_main))
(assert-eq "no sky in the gallery" :nil (sector-sky? s))
(assert-true "but on the crest" (sector-sky? (sector-make '("T" "T" "T" "T" ("#S#") () () :theme 6))))

;the hatch: on the wall nearest, its way out of it
(bind '(x z nx nz) (sector-hatch s :exit))
(assert-true "the exit's hatch is on a wall" (or (= x (dbl 1.5)) (= z (dbl -1.5))))
(assert-eq "facing out of it" +double_1 (abs (+ nx nz)))

;what stands on each tile of a machine
(defq tiles "cadwsWefR" row (sector-make (list "T" "T" "T" "T" (list tiles) '() '() :theme 1)))
(assert-list-eq "each machine its tile" '(:crawler :crawler :skitter :skitter :sentinel :warden :eel :drone :rig)
	(map (# (get :kind %0)) (get :machines row)))
(assert-list-eq "those that lie in wait" '(1 3)
	(filter! (lambda (i) (> (get :delay (elem-get (get :machines row) i)) +double_0)) (map! (const !) '() 0 9)))
(assert-list-eq "and those held back" '(:crawler :skitter)
	(map (# (get :kind %0)) (get :reserves (sector-make '("T" "T" "T" "T" ("rq") () () :theme 1)))))
