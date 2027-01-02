;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the most of each part of a query's scores, of ./scores_many.shader, which says
; nothing of a place that is of no token
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

(definput :int from 0)
(definput :int kept 1)
(definput :int parts 1)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i parts) n (* (- i (* one parts)) +part) most -1e30f)
	(for (k 0 +part)
		(when (>= (+ n k) kept) (break))
		(if (>= (seen (/ one +full_heads) (+ n k)) 0) (setq most (max most (elem-get work (+ from (* one kept) n k))))))
	(elem-set work (+ to i) most))
