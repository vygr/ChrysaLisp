;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the most of each part of a query's scores
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int kept 1)
(definput :int parts 1)
(definput :int to 0)

(defconst fours (/ +part 4))

(defun main :void (:int i)
	;four at a time, as one after another is most of what this takes. What is kept need not be a whole number of fours: past
	;the last it is the last again, never the first of the next
	(defq one (/ i parts) n (* (- i (* one parts)) +part) at (+ from (* one kept)) end (- kept 1) most (vec4 -1e30f))
	(for (k 0 fours)
		(defq p (+ n (* k 4)))
		(when (> p end) (break))
		(setq most (max most (vec4 (elem-get work (+ at p)) (elem-get work (+ at (min (+ p 1) end)))
			(elem-get work (+ at (min (+ p 2) end))) (elem-get work (+ at (min (+ p 3) end)))))))
	(elem-set work (+ to i) (max (max (:x most) (:y most)) (max (:z most) (:w most)))))
