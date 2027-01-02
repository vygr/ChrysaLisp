;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much each group of tokens is for a token, by the index, and less than
; none for one that was not whole yet
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int past 0)
(definput :int groups 1)
(definput :int keys 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i groups) group (- i (* token groups)) all -1.0)
	(when (< group (/ (+ past token 1) +index_group))
		(setq all 0.0)
		(for (h 0 +index_heads)
			(defq x (+ from (* (+ (* token +index_heads) h) +index_head)) y (+ keys (* group +index_head)) sum 0.0)
			(for (k 0 32)
				(setq sum (+ sum (dot (work4 x) (vec4 (elem-get state y) (elem-get state (+ y 1)) (elem-get state (+ y 2)) (elem-get state (+ y 3)))))
					x (+ x 4) y (+ y 4)))
			(setq all (+ all (max sum 0.0)))))
	(elem-set work (+ to i) all))
