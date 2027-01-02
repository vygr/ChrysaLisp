;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how many tokens of each slice want each expert
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq start (* (/ i +experts) slice_wants) e (mod i +experts) many 0)
	(for (n 0 slice_wants)
		(when (>= (+ start n) wants) (break))
		(if (= (pick-of (+ start n)) e) (setq many (+ many 1))))
	(elem-set work (+ crowd i) (float many)))
