;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the experts a token is to have: those most wanted, the first of them first,
; and how much each is. An index for each expert, which counts those wanted
; more
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +experts) e (- i (* token +experts)) at (+ from (* token +choose_rows)) much (elem-get work (+ at e)) before 0)
	(for (k 0 +experts)
		(defq other (elem-get work (+ at k)))
		(if (or (> other much) (and (= other much) (< k e))) (setq before (+ before 1))))
	(when (< before +picked)
		(elem-set work (+ to (* token +pick_size) before) (float e))
		(elem-set work (+ to (* token +pick_size) +picked before) much)))
