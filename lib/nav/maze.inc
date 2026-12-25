;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; mazes with one way, and one only, between any two cells of them. What
; steps there may be is a table, as that of a flood, ./flood.inc: for each
; cell +flood_ways numbers, what each way adds to a cell, 0 none, and the
; way back is the one two on. So a maze may be of any shape, or of rooms of
; a board, each a maze of its own, if no step is from one to another.
;
; They are of a seed, and give back the next number of it: the same maze
; every time and on every machine, (rnd-hash-next) of lib/math/random.inc.
;
; Both are in VP, ./lisp.vp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./consts.inc")

(ffi "lib/nav/maze_dig" maze-dig)
; (maze-dig adds been opened trail rnd) -> rnd
(ffi "lib/nav/maze_grow" maze-grow)
; (maze-grow adds been opened live rnd many branch) -> rnd

;module
(env-push)

(defun maze-dug (adds been rnd)
	; (maze-dug adds been rnd) -> (opened rnd)
	;a maze of the cells not been in, been a 0 for each, or a 1, and all are
	;after: dug from the first of them on, straight on as likely as not if it
	;can be, till there is no way on, then from the last cell that has one,
	;and from the next cell not come to so. A 1 for each way out of a cell
	;that is open, both ways, and the next number of the seed
	(defq opened (fill (cap (length adds) (nums)) (length adds) 0))
	(list opened (maze-dig adds been opened (cat been) rnd)))

(defun maze-grown (adds been live branch rnd)
	; (maze-grown adds been live branch rnd) -> (opened rnd)
	;a maze grown round some cells, that are been in by this: from any of
	;them a branch no longer than so many cells, straight on as likely as not
	;if it can be, and then from any of those there are. As (maze-dug) gives
	;it, but what is between the first cells is not said
	(defq opened (fill (cap (length adds) (nums)) (length adds) 0) trail (cat been))
	(each (# (elem-set been %0 1) (elem-set trail (!) %0)) live)
	(list opened (maze-grow adds been opened trail rnd (length live) branch)))

;module
(export-symbols '(maze-dug maze-grown))
(env-pop)
