;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how well each of those likely at each place goes after each of those likely at
; the one before: an index is two of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;the lists of ./best.shader, a place each, what each place is, the token that is gone on from, and how many guesses
(definput :int from 0)
(definput :int places 0)
(definput :int ids 0)
;how a token is as the one before, and as the one after, a row each
(definput :int before 0)
(definput :int after 0)
(definput :int to 0)

(defconst fours (/ +draft_rank 4))

(defun id-of :int (:int place choice)
	(int (elem-get work (+ from (* place +best_two) +best choice))))

(defun main :void (:int i)
	(defq n (/ i (* +draft_choice +draft_choice)) k (mod i +draft_choice) was (int (elem-get work ids)) sum (elem-get work (+ from (* n +best_two) k)))
	;the first is after the token that there is, whichever it is asked of
	(if (> n 0) (setq was (id-of (- n 1) (mod (/ i +draft_choice) +draft_choice))))
	(defq x (* was (/ +draft_rank 2)) y (* (id-of n k) (/ +draft_rank 2)) at (+ places (* n +draft_rank)))
	(for (c 0 fours)
		(setq sum (+ sum (dot (* (halves4 (+ before x (* c 2))) (work4 (+ at (* c 4)))) (halves4 (+ after y (* c 2)))))))
	(elem-set work (+ to i) sum))
