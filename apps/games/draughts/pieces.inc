;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Draughts, the shapes of its men, as lib/table/board.inc has them, of the round
; man of lib/table/men.inc: a king is two, one on the other, and a stud of trim.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/shape.inc")
(import "lib/table/men.inc")

(defun draughts-men ()
	; (draughts-men) -> (((shape rise) ...) ...)
	;by what they are: a plain man, a ring of trim round what is let in, and a king
	(defq plain (table-disc))
	(list
		(list (list plain 0))
		(list (list (table-disc '((:step 0))) 0) (list plain 0)
			(list (nest-shape (nest-part +nest_kind_ellipsoid +part_white_trim '(0.85d 0.5d 0.85d))) 1.7))))
