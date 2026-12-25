;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;what the tests of Low Water's writing share: a page, what is written on
;it, and a game to write of
(import "apps/games/low_water/hud.inc")

(page-new 1280 720)
(defun ink-of (what)
	; (ink-of what) -> ((x y w h ...) ...)
	;what a (lambda () ...) writes on a page of its own, a list for each
	(setq *ink* (doubles))
	(what)
	(partition *ink* +ink_size))
(defun wrote (what) (length (ink-of what)))
(defun game-now (&rest vals)
	; (game-now [key val] ...) -> game
	(defq g (mission-begin 0))
	(if (nempty? vals) (apply (const def) (cat (list g) vals)))
	g)
