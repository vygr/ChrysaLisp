;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how many tokens want each expert, and every block and place empty: an index
; for each thing there is of a crowd
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq many 0)
	(when (< i +experts)
		(for (n 0 +wants_most)
			(when (>= n wants) (break))
			(if (= (pick-of n) i) (setq many (+ many 1)))))
	(elem-set work (+ crowd i) (float many)))
