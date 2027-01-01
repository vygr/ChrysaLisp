;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where the eye goes for all of a table's board, and its men, to be in the
; frame, and in the middle of it, whichever way it looks.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")
(import "././consts/numbers.inc")
(import "./names.inc")

;how much of the frame it is to fill, and how high a king in a corner is
(defq +fit_part 0.94d +fit_high 68 +fit_goes 8
	;how many ways round it is looked at in a quarter turn, its four corners being the rest of a turn
	+fit_turns 16)

;the foot of the frame at each corner, and the head of a man on each corner square
(defq *fit_places* (apply (const cat) (map (lambda ((out up))
	(map (lambda ((x z)) (doubles (n2d (* x out)) (n2d up) (n2d (* z out)))) '((-1 -1) (1 -1) (-1 1) (1 1))))
	(list (list +table_frame (neg +table_top_down)) (list +table_half +fit_high)))))

;the same as the board has been turned all the way round, each a circle
(defun table-fit-round (places)
	; (table-fit-round (place ...)) -> (place ...)
	(apply (const cat) (map! (lambda ()
		(defq turn (/ (* (n2d (!)) +double_hpi) (const (n2d +fit_turns))) c (cos turn) s (sin turn))
		(map (lambda ((x y z)) (doubles (- (* x c) (* z s)) y (+ (* x s) (* z c)))) places)) (list) 0 +fit_turns)))
(defq *fit_round* (table-fit-round *fit_places*))

(defun table-fit-ends (vals)
	; (table-fit-ends (num ...)) -> (least most)
	(list (reduce (const min) vals) (reduce (const max) vals)))

(defun table-fit-middle (vals deeps mid)
	; (table-fit-middle (num ...) (num ...) num) -> num
	;the middle moved to where what is furthest to each side of it is seen as far off it as the other
	(defq seen (map (# (/ (- %0 mid) %1)) vals deeps))
	(bind '(least most) (table-fit-ends seen))
	(defq deep (# (elem-get deeps (find %0 seen))))
	(+ mid (/ (+ least most) (+ (recip (deep least)) (recip (deep most))))))

(defun table-fit (right up forward spread lens flat &optional places)
	; (table-fit right up forward spread lens flat [places]) -> (across high off)
	;how far the eye goes across and up from the middle of the board, and back from it, for a frame that sees
	;so far each way at a distance of 1. With its lines side by side, flat, off is how far up it is to see.
	;It is *fit_places* that are to be in it, or others, *fit_round*
	(bind '(xs ys fars) (map (lambda (way) (map (# (vec-dot %0 way)) (ifn places *fit_places*))) (list right up forward)))
	(bind '(left most_right) (table-fit-ends xs)) (bind '(low top) (table-fit-ends ys))
	(defq across (* 0.5d (+ left most_right)) high (* 0.5d (+ low top)) wide (* spread +fit_part) tall (* lens +fit_part))
	(cond
		(flat (list across high (max (/ (* 0.5d (- top low)) +fit_part) (/ (* 0.5d (- most_right left) lens) wide))))
		(:t (defq back (lambda ()
				(reduce (const max) (map (# (- (max (/ (abs (- %0 across)) wide) (/ (abs (- %1 high)) tall)) %2)) xs ys fars)))
				off (back))
			;the nearer a place the bigger it is, so its middle is not the board's, and how far back goes with it
			(times +fit_goes
				(defq deeps (map (# (+ off %0)) fars))
				(setq across (table-fit-middle xs deeps across) high (table-fit-middle ys deeps high) off (back)))
			(list across high off))))
