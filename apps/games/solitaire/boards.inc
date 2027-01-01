;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Solitaire, the boards there are: where the holes of each are, which one is
; empty to begin with, and every jump there is, from a hole over the next to
; the one after it. A hole is known by its square, lib/table/squares.inc, and by
; its number, the first 0, that is its bit in a position: one is set for each
; marble there is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")
(import "lib/table/squares.inc")

;a board: its name, its rows, an o to a hole, is it laid as a triangle is, each row half a hole along from the last,
;how far apart its holes are, and the one that is empty. The French one can not be ended from the middle
(enums +peg 0
	(enum name rows slanted apart empty))
(defq *peg_boards* '(
	("Triangle" ("o" "oo" "ooo" "oooo" "ooooo") :t 52 0x00)
	("English" ("  ooo" "  ooo" "ooooooo" "ooooooo" "ooooooo" "  ooo" "  ooo") :nil 40 0x33)
	("French" ("  ooo" " ooooo" "ooooooo" "ooooooo" "ooooooo" " ooooo" "  ooo") :nil 40 0x20))
	+peg_first 1)

;a jump, by the numbers of its three holes
(enums +jump 0
	(enum from over to))

;module
(env-push)

(defun peg-holes (which)
	; (peg-holes which) -> (at ...)
	;the squares of a board's holes, by their numbers
	(defq out (list))
	(each (lambda (row)
			(defq rank (* (!) +rank))
			(each (# (if (eql %0 "o") (push out (+ (!) rank)))) row))
		(elem-get (elem-get *peg_boards* which) +peg_rows))
	out)

(defun peg-jumps (which)
	; (peg-jumps which) -> ((from over to) ...)
	(defq holes (peg-holes which) out (list)
		ways (cat (list 1 +rank -1 (neg +rank)) (if (elem-get (elem-get *peg_boards* which) +peg_slanted) (list (+ +rank 1) (neg (+ +rank 1))) '())))
	(each (lambda (at)
			(defq from (!))
			(each (lambda (way)
					(and (defq over (find (+ at way) holes)) (defq to (find (+ at way way) holes)) (push out (list from over to)))) ways))
		holes)
	out)

(defun peg-start (which)
	; (peg-start which) -> bits
	;every hole with a marble in it but the one
	(defq holes (peg-holes which))
	(logxor (dec (<< 1 (length holes))) (<< 1 (find (elem-get (elem-get *peg_boards* which) +peg_empty) holes))))

;module
(export-symbols '(*peg_boards* +peg_first peg-holes peg-jumps peg-start))
(env-pop)
