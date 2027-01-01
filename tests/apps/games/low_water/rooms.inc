;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;what the tests of Low Water share: a game of one small sector, made from
;a map, and steps of it
(import "apps/games/low_water/levels.inc")

(defun room-of (tiles &rest more)
	; (room-of tiles [key val] ...) -> sector
	(sector-make (cat (list "TEST" "TEST" "TEST" "TEST" tiles '((1 1)) '((1 1)))
		(if (find :theme more) more (cat '(:theme 1) more)))))

(defun game-in (sector &rest vals)
	; (game-in sector [key val] ...) -> game
	;a game whose one mission is the one sector, the runner at its start,
	;its machines there
	(setq *missions* (list (mission-make (list sector) :name "TEST" :rates (doubles (dbl 0.01)))))
	(bind '(x z) (get :start sector))
	(apply (const game-make) (cat (list :x x :z z :machines (map (const machine-copy) (get :machines sector))) vals)))

(defun close? (a b &optional by)
	; (close? a b [by]) -> :nil | :t
	(< (abs (- a b)) (ifn by (dbl 0.001))))
