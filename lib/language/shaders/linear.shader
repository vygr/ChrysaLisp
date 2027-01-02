;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes by the vectors of a few tokens: one of the parts of a row,
; +row_groups of its groups, by up to +row_tokens tokens at once, as it is the
; reading and the unpacking of the bytes that takes the time. What a byte
; stands for is scale * byte + bias, those of its group
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int groups 32)
(definput :int rows 2048)
(definput :int tokens 1)
;where the vectors are, and how far from one to the next
(definput :int from 0)
(definput :int stride 2048)
(definput :int to 0)

(defun four-of :vec4 (:int v g at k)
	;four of the numbers of a row, of a group
	(+ (* (unpack-unorm (elem-get weights (+ v (* g +group_ints) k))) (* (half scales (+ at g)) 255.0)) (vec4 (half biases (+ at g)))))

(defun by-four :vec4 (:vec4 four :int x)
	;them by those of four tokens
	(vec4 (dot four (work4 x)) (dot four (work4 (+ x stride))) (dot four (work4 (+ x (* 2 stride)))) (dot four (work4 (+ x (* 3 stride))))))

(defun main :void (:int i)
	;up to four tokens, or a matrix bigger than what the GPU has of its own, go along each row, as the bytes are in memory.
	;More go through the one part of every row and then the next, as it is the tokens' numbers that are read the most. And how
	;many tokens there are is asked the once, not for every four numbers
	(defq parts (/ groups +row_groups) lines (* rows (/ (+ tokens +row_tokens -1) +row_tokens))
		along (or (<= tokens 4) (> rows +rows_many)) line (if along (/ i parts) (mod i lines)) part (if along (- i (* line parts)) (/ i lines))
		block (/ line rows) row (- line (* block rows)) at (+ (* row groups) (* part +row_groups)) v (+ bytes (* at +group_ints))
		x (+ from (* block +row_tokens stride) (* part +row_part)) left (- tokens (* block +row_tokens)) sum 0.0 one (vec4 0.0) two (vec4 0.0))
	(cond
		((= left 1)
			(for (g 0 +row_groups) (for (k 0 +group_ints)
				(setq sum (+ sum (dot (four-of v g at k) (work4 (+ x (* g +group) (* k 4)))))))))
		((<= left 4)
			(for (g 0 +row_groups) (for (k 0 +group_ints)
				(setq one (+ one (by-four (four-of v g at k) (+ x (* g +group) (* k 4))))))))
		(:t (for (g 0 +row_groups) (for (k 0 +group_ints)
				(defq four (four-of v g at k) n (+ x (* g +group) (* k 4)))
				(setq one (+ one (by-four four n)) two (+ two (by-four four (+ n (* 4 stride)))))))))
	(defq apart (* rows parts) at_to (+ to (* block +row_tokens apart) (* row parts) part))
	(elem-set work at_to (if (= left 1) sum (:x one)))
	(if (> left 1) (elem-set work (+ at_to apart) (:y one)))
	(if (> left 2) (elem-set work (+ at_to (* 2 apart)) (:z one)))
	(if (> left 3) (elem-set work (+ at_to (* 3 apart)) (:w one)))
	(if (> left 4) (elem-set work (+ at_to (* 4 apart)) (:x two)))
	(if (> left 5) (elem-set work (+ at_to (* 5 apart)) (:y two)))
	(if (> left 6) (elem-set work (+ at_to (* 6 apart)) (:z two)))
	(if (> left 7) (elem-set work (+ at_to (* 7 apart)) (:w two))))
