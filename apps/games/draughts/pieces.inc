;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Draughts, the shapes of its men, as lib/table/board.inc has them: each is
; turned, lib/nest/turned.inc, in the sizes of a square of 10 that the men of
; Chess are drawn in. What is let in on his top is of a side's jewel, and a king
; is two men, one on the other, and a stud of trim.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/turned.inc")
(import "lib/nest/shape.inc")
(import "lib/table/names.inc")

(defun piece-disc (top)
	; (piece-disc (stroke ...)) -> shape
	;a man up to his top: a plain edge with a line of trim about it
	(nest-turned +part_white_body 3.55 (cat (list '(:to 0.14 3.7) '(:to 0.46 3.7) (list :stuff +part_white_trim) '(:bead 0.3 0.12) (list :stuff +part_white_body)
		'(:to 0.46 3.7) '(:to 0.14 3.55)) top)))

(defun draughts-men ()
	; (draughts-men) -> (((shape rise) ...) ...)
	;by what they are: a plain man, a ring of trim round what is let in, and a king
	(defq ring (list '(:step 2.5) (list :stuff +part_white_trim) '(:bead 0.16 0.08) (list :stuff +part_white_jewel) '(:step 2.42) '(:dome 0.14))
		plain (piece-disc ring))
	(list
		(list (list plain 0))
		(list (list (piece-disc '((:step 0))) 0) (list plain 0)
			(list (nest-shape (nest-part +nest_kind_ellipsoid +part_white_trim '(0.85d 0.5d 0.85d))) 1.7))))

(defun piece-sides (design)
	; (piece-sides design) -> (design design)
	;white's men of a design and black's, each as big as it is on the board
	(map (lambda (on)
			(map (lambda (shapes)
					(map (lambda ((shape rise)) (list (nest-scaled shape +table_scale (# (+ %0 on))) (* (n2d rise) (const (n2d +table_scale))))) shapes)) design))
		(list 0 (- +part_black_body +part_white_body))))
