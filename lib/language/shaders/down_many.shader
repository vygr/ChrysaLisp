;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the second half of each expert for all the tokens that want it, and after those
; of the one all have: what each gives is a part of the answer, +taken of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd_block.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int shared_bytes 0)
(definput :int shared_scales 0)
(definput :int shared_biases 0)
;what each want's is let through, in order, and then that of the one all have of each token
(definput :int from 0)
(definput :int to 0)

(defproduct work +expert :bytes work weights :many)

(defconst across (/ +wide +product_rows))

(defun all-have :bool (:int block)
	(>= (/ block across) +crowd_blocks))

(defun first-token :int (:int block)
	(* (- (/ block across) +crowd_blocks) +crowd_lines))

(defun wanted :bool (:int block)
	(if (all-have block) (< (* (first-token block) +picked) wants) (>= (block-whose (/ block across)) 0)))

(defun lines :int (:int block)
	(if (all-have block) (- (/ wants +picked) (first-token block)) (block-lines (/ block across))))

(defun beside :int (:int block)
	(mod block across))

(defun left :int (:int block line)
	(+ from (* (+ (if (all-have block) (+ wants (first-token block)) (block-first (/ block across))) line) +expert)))

(defun row-at :int (:int block row)
	(+ (* (mod block across) +product_rows) row (if (all-have block) 0 (* (block-whose (/ block across)) +wide))))

(defun right :int (:int block row)
	(+ (if (all-have block) shared_bytes bytes) (* (row-at block row) (/ +expert 4))))

(defun scale :int (:int block row)
	(+ (* (if (all-have block) shared_scales scales) 2) (* (row-at block row) (/ +expert +group))))

(defun bias :int (:int block row)
	(+ (* (if (all-have block) shared_biases biases) 2) (* (row-at block row) (/ +expert +group))))

(defun place :int (:int block line row)
	(defq one (/ block across) token 0 p +picked)
	(if (>= line (lines block)) (return -1))
	(cond
		((all-have block) (setq token (+ (first-token block) line)))
		(:t (defq want (filed +crowd_order (+ (block-first one) line)))
			(setq token (/ want +picked) p (mod want +picked))))
	(+ to (* (+ (* token +wide) (* (mod block across) +product_rows) row) +taken) p))
