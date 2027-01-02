;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the guesses, one after another: of those that are likely at each place, the one
; that is so and goes best after the one before it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;the lists of ./best.shader, a place each, what each place is, the token that is gone on from, and how many guesses
(definput :int from 0)
(definput :int places 0)
(definput :int ids 0)
(definput :int guesses 1)
;how a token is as the one before, and as the one after, a row each
(definput :int before 0)
(definput :int after 0)
(definput :int to 0)

(defun main :void (:int i)
	;there is the one of these, as each guess is by the last
	(when (= i 0)
		(defq last_one (int (elem-get work ids)))
		(for (n 0 +draft_most)
			(when (>= n guesses) (break))
			(defq most -1e30f next last_one list_at (+ from (* n +best_two)))
			(for (k 0 +draft_choice)
				(defq id (int (elem-get work (+ list_at +best k))) sum (elem-get work (+ list_at k)))
				(for (c 0 +draft_rank)
					(setq sum (+ sum (* (half before (+ (* last_one +draft_rank) c)) (elem-get work (+ places (* n +draft_rank) c))
						(half after (+ (* id +draft_rank) c))))))
				(when (> sum most) (setq most sum next id)))
			(setq last_one next)
			(elem-set work (+ to n) (float next)))))
