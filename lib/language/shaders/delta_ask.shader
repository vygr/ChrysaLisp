;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the keys and the queries of so many tokens find in each column, as it is
; before them all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_turn.shader")

(defproduct work +head)

(defconst across (/ twice +product_rows))

(defun row-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun left :vec4 (:int block line k)
	(work4 (+ heads (* (column-of block line across) +head) k)))

(defun right :vec4 (:int block row k)
	(work4 (+ (unit-at (* turn +delta_some) (/ (column-of block 0 across) +head (/ value_heads key_heads)) (row-of block row)) k)))

(defun place :int (:int block line row)
	(+ asked (* (column-of block line across) twice) (row-of block row)))
