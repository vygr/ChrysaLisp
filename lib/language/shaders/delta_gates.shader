;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much each head keeps as each token comes, and how much it puts right. An
; index is a head of so many tokens
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_block.shader")

;the rows' parts
(definput :int from 0)
(definput :int parts 1)
(definput :int rate 0)
(definput :int lean 0)

(defun main :void (:int i)
	(defq head (mod i value_heads) all 1.0)
	(for (t 0 +delta_some)
		(defq token (+ (* (/ i value_heads) +delta_some) t) at (+ gates (* (+ (* i +delta_some) t) gate_size)) keep 1.0 much 0.0)
		;past the last token nothing is let go of or put right
		(when (< token tokens)
			(defq rows (+ from (* token +delta_rows parts)) a (+ (parts-sum (+ rows (* (+ +delta_forget head) parts)) parts) (half lean head)))
			(setq keep (exp (- (* (exp (half rate head)) (if (> a 0.0) (+ a (log (+ 1.0 (exp (- a))))) (log (+ 1.0 (exp a)))))))
				much (sigmoid (parts-sum (+ rows (* (+ +delta_write head) parts)) parts))))
		(setq all (* all keep))
		(elem-set work at keep)
		(elem-set work (+ at 1) much)
		(elem-set work (+ at 2) all))
	(setq all 1.0)
	(for (n 0 +delta_some)
		(defq t (- +delta_some 1 n) at (+ gates (* (+ (* i +delta_some) t) gate_size)))
		(elem-set work (+ at 3) all)
		(setq all (* all (elem-get work at)))))
