;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes by the vectors of some tokens, a block of tokens by rows at
; once, for the kernels that are that product: how big a block is, and how much
; of a row, is theirs to say, (defproduct). What a byte stands for is
; scale * byte + bias, those of its group, +group
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./product_block.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)

(defun left :int (:int block line)
	(+ from (* (token-of block line) stride) (* (cut-of block) +product_count)))

(defun part-of :int (:int block row)
	;which part of which row. Past the last row it is the last, as nothing after it is this matrix's to read
	(+ (* (min (row-of block row) (- rows 1)) cuts) (cut-of block)))

(defun right :int (:int block row)
	(+ bytes (* (part-of block row) (/ +product_count 4))))

(defun group-of :int (:int block row run)
	(+ (* (part-of block row) (/ +product_count +group)) run))

(defun scale :float (:int block row run)
	(half scales (group-of block row run)))

(defun bias :float (:int block row run)
	(half biases (group-of block row run)))
