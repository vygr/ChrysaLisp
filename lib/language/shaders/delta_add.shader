;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each of so many tokens adds to each column
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_turn.shader")

(definput :int values 0)

(defproduct work +delta_some)

(defconst across (/ +delta_some +product_rows))

(defun row-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun wrong :float (:int column t)
	;how far what a token's key finds is from its value
	(defq token (+ (* turn +delta_some) t))
	(if (< token tokens) (- (elem-get work (+ values (* token +streams_wide) +heads_wide column))
		(* (gate (which-of column) t 2) (elem-get work (+ asked (* column twice) t)))) 0.0))

(defun left :vec4 (:int block line k)
	(defq column (column-of block line across))
	(vec4 (wrong column k) (wrong column (+ k 1)) (wrong column (+ k 2)) (wrong column (+ k 3))))

(defun right :vec4 (:int block row k)
	(work4 (+ solved (* (+ (* (which-of (column-of block 0 across)) +delta_some) (row-of block row)) +delta_some) k)))

(defun place :int (:int block line row)
	(+ change (* (column-of block line across) +delta_some) (row-of block row)))
