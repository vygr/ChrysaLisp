;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of halves, floats kept in their top 16 bits, by the vectors of a few
; tokens, its rows in parts of +row_part
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./product_block.shader")

(definput :int matrix 0)

(defproduct work +row_part)

(defun left :vec4 (:int block line k)
	(defq token (token-of block line))
	(if (< token tokens) (work4 (+ from (* token stride) (* (cut-of block) +product_count) k)) (vec4 0.0)))

(defun right :vec4 (:int block row k)
	(halves4 (+ matrix (/ (+ (* (+ (* (row-of block row) cuts) (cut-of block)) +product_count) k) 2))))
