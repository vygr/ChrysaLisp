;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how many groups of tokens are more for a token than each is, or as much and
; before it: an index for each part of the others, for each group
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int groups 1)
(definput :int parts 1)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i parts) n (* (- i (* one parts)) +part) token (/ one groups) group (- one (* token groups)) at (+ from (* token groups))
		much (elem-get work (+ at group)) before 0)
	(for (k 0 +part)
		(when (>= (+ n k) groups) (break))
		(defq other (elem-get work (+ at n k)))
		(if (or (> other much) (and (= other much) (< (+ n k) group))) (setq before (+ before 1))))
	(elem-set work (+ to i) (float before)))
