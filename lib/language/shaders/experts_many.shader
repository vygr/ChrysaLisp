;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the first half of each expert for all the tokens that want it: its gate, then
; what the gate is to let through, a row's whole sum
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd_block.shader")

(definput :int gate_bytes 0)
(definput :int gate_scales 0)
(definput :int gate_biases 0)
(definput :int up_bytes 0)
(definput :int up_scales 0)
(definput :int up_biases 0)
;the numbers of ./crowd_rows.shader
(definput :int from 0)
(definput :int to 0)

(defproduct work +wide :bytes work weights :many)

;how many blocks there are across the rows of both
(defconst across (/ (* 2 +expert) +product_rows))

(defun row-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun row-at :int (:int block row)
	(+ (* (block-whose (/ block across)) +expert) (logand (row-of block row) (- +expert 1))))

(defun wanted :bool (:int block)
	(>= (block-whose (/ block across)) 0))

(defun lines :int (:int block)
	(block-lines (/ block across)))

(defun beside :int (:int block)
	(mod block across))

(defun left :int (:int block line)
	(+ from (* (+ (block-first (/ block across)) line) +wide)))

(defun right :int (:int block row)
	(+ (if (< (row-of block row) +expert) gate_bytes up_bytes) (* (row-at block row) (/ +wide 4))))

(defun scale :int (:int block row)
	(+ (* (if (< (row-of block row) +expert) gate_scales up_scales) 2) (* (row-at block row) (/ +wide +group))))

(defun bias :int (:int block row)
	(+ (* (if (< (row-of block row) +expert) gate_biases up_biases) 2) (* (row-at block row) (/ +wide +group))))

(defun place :int (:int block line row)
	(defq one (/ block across))
	(if (>= line (block-lines one)) -1
		(+ to (* (filed +crowd_order (+ (block-first one) line)) 2 +expert) (row-of block row))))
