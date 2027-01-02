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

(defun which-of :int (:int block)
	(mod (/ block (* across cuts)) +picked))

(defun expert-of :int (:int block)
	(picked-by (token-of block) (which-of block)))

(defun lines :int (:int block)
	(want (token-of block) (which-of block) 1))

(defun line-want :int (:int block line)
	(want (token-of block) (which-of block) (+ line 2)))

(defun row-of :int (:int block row)
	(+ (* (mod (/ block cuts) across) +product_rows) row))

(defun line-of :int (:int block line)
	(+ (* (/ (token-of block) team) team) (if (<= (lines block) 2) (/ (max (line-want block line) 0) +taken) line)))

(defun wanted :bool (:int block)
	(= (first-of (token-of block) (which-of block)) (+ (* (mod (token-of block) team) +taken) (which-of block))))

(defun left :int (:int block line)
	(+ from (* (line-of block line) +wide_apart) (* (mod block cuts) +row_part)))

(defun part-of :int (:int block row)
	(+ (* (+ (* (expert-of block) +expert) (logand (row-of block row) (- +expert 1))) cuts) (mod block cuts)))

(defun right :int (:int block row)
	(+ (if (< (row-of block row) +expert) gate_bytes up_bytes) (* (part-of block row) (/ +row_part 4))))

(defun scale :int (:int block row)
	(+ (* (if (< (row-of block row) +expert) gate_scales up_scales) 2) (* (part-of block row) +row_groups)))

(defun bias :int (:int block row)
	(+ (* (if (< (row-of block row) +expert) gate_biases up_biases) 2) (* (part-of block row) +row_groups)))

(defun place :int (:int block line row)
	(defq one (line-want block line))
	(if (< one 0) -1 (+ to (* (+ (* (+ (* (line-of block line) +picked) (mod one +taken)) 2 +expert) (row-of block row)) cuts) (mod block cuts))))
