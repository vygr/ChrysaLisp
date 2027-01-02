;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of halves, floats kept in their top 16 bits, by the vectors of a few
; tokens: as ./linear.shader, a part of a row by up to +row_tokens of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int matrix 0)
(definput :int wide 2048)
(definput :int rows 2048)
(definput :int tokens 1)
;where the vectors are, and how far from one to the next
(definput :int from 0)
(definput :int stride 2048)
(definput :int to 0)

(defun two-of :vec4 (:int at)
	;four of the numbers of a row
	(defq a (elem-get weights at) b (elem-get weights (+ at 1)))
	(vec4 (bits-float (<< a 16)) (bits-float (logand a 0xffff0000)) (bits-float (<< b 16)) (bits-float (logand b 0xffff0000))))

(defun by-four :vec4 (:vec4 four :int x)
	;them by those of four tokens
	(vec4 (dot four (work4 x)) (dot four (work4 (+ x stride))) (dot four (work4 (+ x (* 2 stride)))) (dot four (work4 (+ x (* 3 stride))))))

(defun main :void (:int i)
	(defq parts (/ wide +row_part) line (/ i parts) part (- i (* line parts))
		block (/ line rows) row (- line (* block rows)) v (+ matrix (/ (+ (* row wide) (* part +row_part)) 2))
		x (+ from (* block +row_tokens stride) (* part +row_part)) left (- tokens (* block +row_tokens)) sum 0.0 one (vec4 0.0) two (vec4 0.0))
	(cond
		((= left 1)
			(for (k 0 128) (setq sum (+ sum (dot (two-of (+ v (* k 2))) (work4 (+ x (* k 4))))))))
		((<= left 4)
			(for (k 0 128) (setq one (+ one (by-four (two-of (+ v (* k 2))) (+ x (* k 4)))))))
		(:t (for (k 0 128)
				(defq four (two-of (+ v (* k 2))) n (+ x (* k 4)))
				(setq one (+ one (by-four four n)) two (+ two (by-four four (+ n (* 4 stride))))))))
	(defq apart (* rows parts) at_to (+ to (* block +row_tokens apart) (* row parts) part))
	(elem-set work at_to (if (= left 1) sum (:x one)))
	(if (> left 1) (elem-set work (+ at_to apart) (:y one)))
	(if (> left 2) (elem-set work (+ at_to (* 2 apart)) (:z one)))
	(if (> left 3) (elem-set work (+ at_to (* 3 apart)) (:w one)))
	(if (> left 4) (elem-set work (+ at_to (* 4 apart)) (:x two)))
	(if (> left 5) (elem-set work (+ at_to (* 5 apart)) (:y two)))
	(if (> left 6) (elem-set work (+ at_to (* 6 apart)) (:z two)))
	(if (> left 7) (elem-set work (+ at_to (* 7 apart)) (:w two))))
