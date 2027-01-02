;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes of a great many rows by the vectors of a few tokens: there is
; enough for all of a GPU with each answer whole, and so nothing to add up after
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./matrix.shader")

(defproduct work +wide :bytes work weights)

(defun lines :int (:int block)
	(- tokens (token-of block 0)))
