;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the guesses, one after another: of those that are likely at each place, the one
; that is so and goes best after the one before it, and after them how sure
; each is, of 1, beside the others that were likely there
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;the lists of ./best.shader, a place each, what ./draft_pairs.shader has of them, and how many guesses
(definput :int from 0)
(definput :int pairs 0)
(definput :int guesses 1)
(definput :int to 0)

(defun main :void (:int i)
	;there is the one of these, as each guess is by the last
	(when (= i 0)
		(defq last_one 0)
		(for (n 0 +draft_most)
			(when (>= n guesses) (break))
			(defq most -1e30f all 0.0 next 0 row (+ pairs (* (+ (* n +draft_choice) last_one) +draft_choice)))
			(for (k 0 +draft_choice)
				(defq sum (elem-get work (+ row k)))
				;all that there is so far is by the most of it
				(if (> sum most) (setq all (+ (* all (exp (- most sum))) 1.0) most sum next k) (setq all (+ all (exp (- sum most))))))
			(setq last_one next)
			(elem-set work (+ to n) (elem-get work (+ from (* n +best_two) +best next)))
			(elem-set work (+ to guesses n) (/ 1.0 all)))))
