;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how many tokens of all want each expert, and no block anybody's
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq all 0)
	(when (< i +experts)
		(for (s 0 +crowd_slices)
			;the slices there are: those after are of some time before
			(when (>= (* s slice_wants) wants) (break))
			(setq all (+ all (filed (* s +experts) i)))))
	(elem-set work (+ crowd (if (< i +experts) (+ +crowd_all i) (+ +crowd_whose (- i +experts)))) (float all)))
