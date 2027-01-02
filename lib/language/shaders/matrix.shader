;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes by the vectors of some tokens, a block of tokens by rows at
; once, for the kernels that are that product: how big a block is, and how much
; of a row, is theirs to say, (defproduct). What a byte stands for is
; scale * byte + bias, those of its group, +group
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int rows 2048)
(definput :int tokens 1)
;how many blocks there are across all the rows, and how many parts of +product_count a row is in, each a block and a
;sum of its own
(definput :int across 1)
(definput :int cuts 1)
;where the vectors are, and how far from one to the next
(definput :int from 0)
(definput :int stride 2048)
(definput :int to 0)

(defun token-of :int (:int block line)
	(+ (* (/ block (* across cuts)) +product_lines) line))

(defun row-of :int (:int block row)
	(+ (* (mod (/ block cuts) across) +product_rows) row))

(defun cut-of :int (:int block)
	(mod block cuts))

(defun place :int (:int block line row)
	(defq token (token-of block line) one (row-of block row))
	(if (and (< token tokens) (< one rows)) (+ to (* (+ (* token rows) one) cuts) (cut-of block)) -1))
