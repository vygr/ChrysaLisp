;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each head of a linear attention gives, brought to the one size, and let
; through as far as the gate is open
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int much 0)
;the rows' parts
(definput :int rows 0)
(definput :int parts 1)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +heads_wide) c (- i (* token +heads_wide)) at (* (/ i +head) +head) sum 0.0)
	(for (k 0 32)
		(defq four (work4 (+ from at (* k 4))))
		(setq sum (+ sum (dot four four))))
	(elem-set work (+ to (* token +heads_apart) c) (* (elem-get work (+ from i)) (under-root (/ sum (float +head))) (half much (- i at))
		(sigmoid (parts-sum (+ rows (* (+ (* token +delta_rows) +delta_gate c) parts)) parts)))))
