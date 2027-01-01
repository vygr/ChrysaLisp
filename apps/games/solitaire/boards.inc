;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Solitaire, the boards there are: where the holes of each are, which one is
; empty to begin with, and every jump there is, from a hole over the next to
; the one after it. A hole is known by its square, its rank and its file, less
; than +squares of lib/table/squares.inc, and by its number, the first 0, that is
; its bit in a position: one is set for each marble there is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")
(import "lib/table/squares.inc")

;a board: its name, its rows, an o to a hole and a . to the one that is empty, is it laid as a triangle is, each row
;half a hole along from the last, how far apart its holes are, and how big round its marbles. The French one can not be
;ended from the middle. The German one's are small, for nine in a row and 43 of them in the groove
(enums +peg 0
	(enum name rows slanted apart ball))
(defq *peg_boards* '(
	("Triangle" ("." "oo" "ooo" "oooo" "ooooo") :t 52 15d)
	("English" ("  ooo" "  ooo" "ooooooo" "ooo.ooo" "ooooooo" "  ooo" "  ooo") :nil 40 15d)
	("French" ("  ooo" " ooooo" ".oooooo" "ooooooo" "ooooooo" " ooooo" "  ooo") :nil 40 15d)
	("German" ("   ooo" "   ooo" "   ooo" "ooooooooo" "oooo.oooo" "ooooooooo" "   ooo" "   ooo" "   ooo") :nil 31 12d))
	+peg_first 1
	;from a square to the one a rank on: two more than the longest row at least, so that a jump off the end of one is
	;to no hole
	+hole_rank 12)

;a jump, by the numbers of its three holes
(enums +jump 0
	(enum from over to))

;module
(env-push)

(defun hole-file (at) (% at +hole_rank))
(defun hole-rank (at) (/ at +hole_rank))

(defun peg-holes (which)
	; (peg-holes which) -> (at ...)
	;the squares of a board's holes, by their numbers
	(defq out (list))
	(each (lambda (row)
			(defq rank (* (!) +hole_rank))
			(each (# (if (eql %0 " ") :nil (push out (+ (!) rank)))) row))
		(elem-get (elem-get *peg_boards* which) +peg_rows))
	out)

(defun peg-jumps (which)
	; (peg-jumps which) -> ((from over to) ...)
	(defq holes (peg-holes which) out (list)
		ways (cat (list 1 +hole_rank -1 (neg +hole_rank)) (if (elem-get (elem-get *peg_boards* which) +peg_slanted) (list (+ +hole_rank 1) (neg (+ +hole_rank 1))) '())))
	(each (lambda (at)
			(defq from (!))
			(each (lambda (way)
					(and (defq over (find (+ at way) holes)) (defq to (find (+ at way way) holes)) (push out (list from over to)))) ways))
		holes)
	out)

(defun peg-empty (which)
	; (peg-empty which) -> at
	;the hole that is empty to begin with
	(some (# (if (defq file (find "." %0)) (+ file (* (!) +hole_rank)))) (elem-get (elem-get *peg_boards* which) +peg_rows)))

(defun peg-start (which)
	; (peg-start which) -> bits
	;every hole with a marble in it but the one
	(defq holes (peg-holes which))
	(logxor (dec (<< 1 (length holes))) (<< 1 (find (peg-empty which) holes))))

;module
(export-symbols '(*peg_boards* +peg_first hole-file hole-rank peg-holes peg-jumps peg-empty peg-start))
(env-pop)
