;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what a token adds, of what it is told and those before it are: the matrix of it,
; for each head of so many tokens. An index is a column of that
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_block.shader")

(defun main :void (:int i)
	(defq which (/ i +delta_some) c (- i (* which +delta_some)) at (+ solved (* which +delta_some +delta_some) c) row (+ near (* which +delta_some twice)))
	(for (j 0 +delta_some)
		(defq sum (if (= j c) 1.0 0.0))
		(for (past 0 +delta_some)
			(defq n (+ c past))
			(when (>= n j) (break))
			(setq sum (- sum (* (elem-get work (+ row (* j twice) n)) (elem-get work (+ at (* n +delta_some)))))))
		(elem-set work (+ at (* j +delta_some)) (if (< j c) 0.0 (* (gate which j 1) sum)))))
