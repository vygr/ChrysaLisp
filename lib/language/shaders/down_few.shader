;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the second half of each expert that some of a few tokens want, by all of them
; that do, and of the one all have: what each gives is a part of the answer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sharing.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int shared_bytes 0)
(definput :int shared_scales 0)
(definput :int shared_biases 0)
(definput :int from 0)
(definput :int to 0)

(defproduct work +expert :bytes work weights)

(defconst across (/ +wide +product_rows))

(defun token-of :int (:int block)
	(/ block (* across +taken)))

(defun which-of :int (:int block)
	(mod (/ block across) +taken))

(defun expert-of :int (:int block)
	(picked-by (token-of block) (which-of block)))

(defun line-of :int (:int block line)
	(+ (* (/ (token-of block) team) team) line))

(defun wanted :bool (:int block)
	(defq token (token-of block) mine (mod token team))
	(if (= (which-of block) +picked) (= mine 0) (= (/ (first-of token (expert-of block)) +taken) mine)))

(defun left :int (:int block line)
	(+ from (spread (line-of block line) (+ (* (mod (token-of block) team) +taken) (which-of block)))))

(defun row-at :int (:int block row)
	(+ (* (mod block across) +product_rows) row (if (= (which-of block) +picked) 0 (* (expert-of block) +wide))))

(defun right :int (:int block row)
	(+ (if (= (which-of block) +picked) shared_bytes bytes) (* (row-at block row) (/ +expert 4))))

(defun scale :float (:int block row run)
	(half (if (= (which-of block) +picked) shared_scales scales) (+ (* (row-at block row) (/ +expert +group)) run)))

(defun bias :float (:int block row run)
	(half (if (= (which-of block) +picked) shared_biases biases) (+ (* (row-at block row) (/ +expert +group)) run)))

(defun place :int (:int block line row)
	(defq token (line-of block line) p +picked)
	(if (>= token tokens) (return -1))
	(if (/= (which-of block) +picked) (setq p (place-of token (expert-of block))))
	(if (< p 0) -1 (+ to (* (+ (* token +wide) (* (mod block across) +product_rows) row) +taken) p)))
