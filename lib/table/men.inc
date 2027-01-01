;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The men of a table, what those of more games than one have alike: both sides
; of a design, a round man, as Draughts and Backgammon have, and what he is of in
; each set; and how one goes from place to place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/scalar.inc")
(import "././math/vector.inc")
(import "././nest/turned.inc")
(import "././nest/shape.inc")
(import "./sets.inc")

;module
(env-push)

(defun table-men-sides (design)
	; (table-men-sides design) -> (design design)
	;white's men of a design, (((shape rise) ...) ...), drawn in the sizes of a square of 10, and black's, each as big
	;as it is on the board
	(map (lambda (on)
			(map (lambda (shapes)
					(map (lambda ((shape rise)) (list (nest-scaled shape +table_scale (# (+ %0 on))) (* (n2d rise) (const (n2d +table_scale))))) shapes)) design))
		(list 0 (- +part_black_body +part_white_body))))

(defun table-disc (&optional top)
	; (table-disc [(stroke ...)]) -> shape
	;a round man up to his top: a plain edge with a line of trim about it. And his top, a ring of trim round what is
	;let in, a side's jewel, if it is not said
	(nest-turned +part_white_body 3.55 (cat (list '(:to 0.14 3.7) '(:to 0.46 3.7) (list :stuff +part_white_trim) '(:bead 0.3 0.12) (list :stuff +part_white_body)
			'(:to 0.46 3.7) '(:to 0.14 3.55))
		(ifn top (list '(:step 2.5) (list :stuff +part_white_trim) '(:bead 0.16 0.08) (list :stuff +part_white_jewel) '(:step 2.42) '(:dome 0.14))))))

(defun table-disc-stuffs (num)
	; (table-disc-stuffs num) -> (name ...)
	;what both sides' round men are of in a set, for (:stuffs) of a game. In the first both are of crystal, and told by
	;what is let in: clear men and dark were not told apart. In the others that is of what they are
	(defq row (elem-get *table_sets* num))
	(enum-bind +set row white white_trim black black_trim)
	(if (= num 0) '(:crystal :gold :pearl :crystal :gold :onyx) (list white white_trim white black black_trim black)))

(defun table-part (now began takes)
	; (table-part time began us) -> double
	;how much of its time what began then has gone, 0 to 1
	(if (= takes 0) 1d (max 0d (min 1d (/ (n2d (- now began)) (n2d takes))))))

(defun table-arc (from to k high &optional flat)
	; (table-arc from to double double [:t | :nil]) -> place
	;so much of the way, k, from one place to another, over what is between: so high half way, or near it from the
	;first to the last if it is a flat one
	(defq off (- (* 2d k) 1d) off (if flat (* off off) off))
	(nums-add (nums-add (nums-scale from (- 1d k)) (nums-scale to k)) (doubles 0d (* high (- 1d (* off off))) 0d)))

;module
(export-symbols '(table-men-sides table-disc table-disc-stuffs table-part table-arc))
(env-pop)
