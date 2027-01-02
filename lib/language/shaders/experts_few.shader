;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the first half of each expert that some of a few tokens want, by all of them
; that do: its gate, then what the gate is to let through, in parts of a row
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sharing.shader")

(definput :int gate_bytes 0)
(definput :int gate_scales 0)
(definput :int gate_biases 0)
(definput :int up_bytes 0)
(definput :int up_scales 0)
(definput :int up_biases 0)
(definput :int from 0)
(definput :int to 0)

(defproduct work +row_part :bytes work weights)

(defconst cuts (/ +wide +row_part))
(defconst across (/ (* 2 +expert) +product_rows))

(defun token-of :int (:int block)
	(/ block (* across cuts +picked)))

(defun expert-of :int (:int block)
	(picked-by (token-of block) (mod (/ block (* across cuts)) +picked)))

(defun row-of :int (:int block row)
	(+ (* (mod (/ block cuts) across) +product_rows) row))

(defun line-of :int (:int block line)
	(+ (* (/ (token-of block) team) team) line))

(defun wanted :bool (:int block)
	(defq token (token-of block))
	(= (/ (first-of token (expert-of block)) +taken) (mod token team)))

(defun left :int (:int block line)
	(+ from (* (line-of block line) +wide) (* (mod block cuts) +row_part)))

(defun part-of :int (:int block row)
	(+ (* (+ (* (expert-of block) +expert) (logand (row-of block row) (- +expert 1))) cuts) (mod block cuts)))

(defun right :int (:int block row)
	(+ (if (< (row-of block row) +expert) gate_bytes up_bytes) (* (part-of block row) (/ +row_part 4))))

(defun scale :float (:int block row run)
	(half (if (< (row-of block row) +expert) gate_scales up_scales) (+ (* (part-of block row) +row_groups) run)))

(defun bias :float (:int block row run)
	(half (if (< (row-of block row) +expert) gate_biases up_biases) (+ (* (part-of block row) +row_groups) run)))

(defun place :int (:int block line row)
	(defq token (line-of block line))
	(if (>= token tokens) (return -1))
	(defq p (place-of token (expert-of block)))
	(if (< p 0) -1 (+ to (* (+ (* (+ (* token +picked) p) 2 +expert) (row-of block row)) cuts) (mod block cuts))))
