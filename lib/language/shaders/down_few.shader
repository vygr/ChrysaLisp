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

(defun lines :int (:int block)
	;all there are of the team want the one that all have
	(if (= (which-of block) +picked) (min team (- tokens (* (/ (token-of block) team) team))) (want (token-of block) (which-of block) 1)))

(defun line-want :int (:int block line)
	(if (= (which-of block) +picked) (if (< line (lines block)) (+ (* line +taken) +picked) -1) (want (token-of block) (which-of block) (+ line 2))))

(defun line-of :int (:int block line)
	(+ (* (/ (token-of block) team) team) (if (<= (lines block) 2) (/ (max (line-want block line) 0) +taken) line)))

(defun wanted :bool (:int block)
	(defq mine (mod (token-of block) team) which (which-of block))
	(if (= which +picked) (= mine 0) (= (first-of (token-of block) which) (+ (* mine +taken) which))))

(defun left :int (:int block line)
	(+ from (spread (line-of block line) (+ (* (mod (token-of block) team) +taken) (which-of block)))))

(defun row-at :int (:int block row)
	(+ (* (mod block across) +product_rows) row (if (= (which-of block) +picked) 0 (* (expert-of block) +wide))))

(defun right :int (:int block row)
	(+ (if (= (which-of block) +picked) shared_bytes bytes) (* (row-at block row) (/ +expert 4))))

(defun scale :int (:int block row)
	(+ (* (if (= (which-of block) +picked) shared_scales scales) 2) (* (row-at block row) (/ +expert +group))))

(defun bias :int (:int block row)
	(+ (* (if (= (which-of block) +picked) shared_biases biases) 2) (* (row-at block row) (/ +expert +group))))

(defun place :int (:int block line row)
	(defq one (line-want block line))
	(if (< one 0) -1 (+ to (* (+ (* (line-of block line) +wide) (* (mod block across) +product_rows) row) +taken) (mod one +taken))))
