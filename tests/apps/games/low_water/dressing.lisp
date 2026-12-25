;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/dressing.inc")
(import "apps/games/low_water/levels.inc")
(import "apps/games/low_water/room.inc")

(report-header "Low Water: how a sector is dressed")

(sheets-new)

;a box by its middle and its size, there and back
(assert-list-eq "a box's parts" (dbls '(1.0 2.0 3.0 4.0 6.0 8.0)) (apply (const box-parts) (dbls (list (box-make 1.0 2.0 3.0 4.0 6.0 8.0 +mat_wall)))))

;letters on a wall
(defun painted (words nx nz)
	(setq *boxes* (doubles))
	(stencil words +double_0 +double_0 +double_0 nx nz (dbl 0.1) +mat_yellow_paint)
	(/ (length *boxes*) +instance_size))
(assert-eq "a dash is one box" 1 (painted "-" +double_0 +double_1))
(assert-eq "a space none" 0 (painted " " +double_0 +double_1))
(assert-eq "as many on a wall that faces across" (painted "SECTOR" +double_0 +double_1) (painted "SECTOR" +double_1 +double_0))

;where the lamps are: over the marked way of every sector, inside it
(each (lambda (m)
		(defq mission (!))
		(each (lambda (s)
				(bind '((x0 & z0) (x1 & z1) &ignore) (get :floor s))
				(defq points (lamp-points s))
				(assert-true (str mission "/" (!) " has lamps") (nempty? points))
				(assert-true (str mission "/" (!) " within its walls") (or (sector-sky? s) (every (lambda ((x z))
					(and (<= x0 x x1) (<= z0 z z1))) points))))
			(get :sectors m)))
	*missions*)

;a sector is dressed the same each time it is come to
(assert-list-eq "the same boxes" (first (dressing-make 1 2)) (first (dressing-make 1 2)))
(assert-true "another's not" (nql (length (first (dressing-make 1 2))) (length (first (dressing-make 1 3)))))
