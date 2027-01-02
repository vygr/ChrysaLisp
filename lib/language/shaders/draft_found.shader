;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the parts of what each head of a guess finds made one
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int parts 1)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i +draft_head) c (- i (* one +draft_head)) at (+ from (* one +draft_out parts)) sum 0.0 all 0.0)
	(for (k 0 +kept_most)
		(when (>= k parts) (break))
		(setq sum (+ sum (elem-get work (+ at (* c parts) k))) all (+ all (elem-get work (+ at (* +draft_head parts) k)))))
	(elem-set work (+ to i (* (/ i +wide) +gap)) (/ sum all)))
