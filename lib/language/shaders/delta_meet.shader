;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much the key of each of so many tokens meets the keys and the queries of them
; all, for each head of keys
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_block.shader")

(defproduct work +head)

(defconst across (/ twice +product_rows) down (/ +delta_some +product_lines))

(defun which-keys :int (:int block)
	(/ block (* across down)))

(defun line-of :int (:int block line)
	(+ (* (mod (/ block across) down) +product_lines) line))

(defun row-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun first-of :int (:int block)
	;the first token of them
	(* (/ (which-keys block) key_heads) +delta_some))

(defun left :vec4 (:int block line k)
	(work4 (+ (unit-at (first-of block) (mod (which-keys block) key_heads) (line-of block line)) k)))

(defun right :vec4 (:int block row k)
	(work4 (+ (unit-at (first-of block) (mod (which-keys block) key_heads) (row-of block row)) k)))

(defun place :int (:int block line row)
	(+ meets (* (+ (* (which-keys block) +delta_some) (line-of block line)) twice) (row-of block row)))
