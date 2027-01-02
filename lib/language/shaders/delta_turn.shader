;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the products of ./delta_block.shader that go by turns share, each of a
; block of columns
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_block.shader")

;which so many it is of, those kernels that go by turns, and for each column what its keys and queries find, what its
;tokens add, and what it keeps
(definput :int turn 0)
(definput :int asked 0)
(definput :int change 0)
(definput :int heads 0)

(defun column-of :int (:int block line across)
	(+ (* (/ block across) +product_lines) line))

(defun which-of :int (:int column)
	;the head of this turn that a column is of
	(+ (* turn value_heads) (/ column +head)))
