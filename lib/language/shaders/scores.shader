;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much each query is for the key of each place that it looks at: the queries
; of a token that share a key are the lines, the places the rows. That of a place
; of no token says nothing, (start)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

(definput :int from 0)
;how many places there are
(definput :int kept 1)
(definput :int keys 0)
(definput :int to 0)

(defproduct work +full_head)

;how many blocks there are across the places
(definput :int across 1)

(defun key-of :int (:int block)
	;which of all the tokens' keys
	(/ block across))

(defun place-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun token-at :int (:int block row)
	;the token that is at the place of a row, -1 none
	(defq n (place-of block row))
	(if (< n kept) (seen (/ (key-of block) +full_keys) n) -1))

(defun left :vec4 (:int block line k)
	(/ (work4 (+ from (* (+ (* (key-of block) +full_shared) line) +full_head) k)) (sqrt (float +full_head))))

(defun right :vec4 (:int block row k)
	(defq n (token-at block row) at (+ keys (* (max n 0) +full_keys_wide) (* (mod (key-of block) +full_keys) +full_head) k))
	(if (< n 0) (vec4 0.0) (vec4 (elem-get state at) (elem-get state (+ at 1)) (elem-get state (+ at 2)) (elem-get state (+ at 3)))))

(defun start :float (:int block line row)
	;so low where there is no token that it is nothing to any
	(if (< (token-at block row) 0) -1e30f 0.0))

(defun place :int (:int block line row)
	(defq n (place-of block row))
	(if (< n kept) (+ to (* (+ (* (key-of block) +full_shared) line) kept) n) -1))
