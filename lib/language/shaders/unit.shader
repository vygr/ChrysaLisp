;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the query and the key of each head brought to a length of one, and a query
; then to what the width of a head asks
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +heads_wide) c (- i (* token +heads_wide)) head (* (/ c +head) +head)
		at (+ from (* token +streams_wide)) sum 0.0 x (elem-get work (+ at c)))
	(for (k 0 32)
		(defq four (work4 (+ at head (* k 4))))
		(setq sum (+ sum (dot four four))))
	(setq x (* x (under-root sum)))
	(if (< c +keys_wide) (setq x (/ x (sqrt (float +head)))))
	(elem-set work (+ to i) x))
