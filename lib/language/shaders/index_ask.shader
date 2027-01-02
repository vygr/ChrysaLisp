;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the index of a full attention is asked, each head of it brought to the
; one size and turned by where its token is, and what it is to be asked by,
; kept as it is till there is a group of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int ask_much 0)
(definput :int past 0)
(definput :int kept 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +index_wide) c (- i (* token +index_wide)) rows (+ from (* token +full_rows) +full_index) x (elem-get work (+ rows c)))
	(cond
		((>= c (* +index_heads +index_head))
			(elem-set state (+ kept (* (+ past token -4) +index_head) c) x))
		(:t (defq at (+ rows (* (/ c +index_head) +index_head)) d (- c (* (/ c +index_head) +index_head)) sum 0.0)
			(for (k 0 32)
				(defq four (work4 (+ at (* k 4))))
				(setq sum (+ sum (dot four four))))
			(defq size (under-root (/ sum (float +index_head))))
			(setq x (* x size (+ 1.0 (half ask_much d))))
			(when (< d (* 2 +full_turned))
				(defq other (other-of d))
				(setq x (turned x (* (elem-get work (+ at other)) size (+ 1.0 (half ask_much other))) d (float (+ past token)))))
			(elem-set work (+ to (* token +index_heads +index_head) c) x))))
