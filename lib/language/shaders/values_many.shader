;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each query finds: the queries of a token that share a key are the lines,
; what the values of that key are the rows, and after those how much it looked at
; in all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

;how much each query looks at each place, and the most of each
(definput :int from 0)
(definput :int tops 0)
(definput :int kept 1)
(definput :int values 0)
(definput :int to 0)

(defproduct work +places_most)

;how many blocks there are across the values
(defconst across (/ (+ +full_out (- +product_rows 1)) +product_rows))

(defun query-of :int (:int block line)
	(+ (* (/ block across) +full_shared) line))

(defun number-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun left :vec4 (:int block line k)
	(defq one (query-of block line) token (/ one +full_heads))
	;a place that is of no token is nothing, whatever is there
	(* (exp (min (- (work4 (+ from (* one kept) k)) (vec4 (elem-get work (+ tops one)))) (vec4 0.0)))
		(vec4 (held token k) (held token (+ k 1)) (held token (+ k 2)) (held token (+ k 3)))))

(defun value-at :float (:int at token place)
	(elem-get state (+ at (* (max (seen token place) 0) +full_keys_wide))))

(defun right :vec4 (:int block row k)
	(defq c (number-of block row) one (/ block across) token (/ one +full_keys) out (vec4 1.0)
		at (+ values (* (mod one +full_keys) +full_head) c))
	(if (< c +full_head) (setq out (vec4 (value-at at token k) (value-at at token (+ k 1)) (value-at at token (+ k 2)) (value-at at token (+ k 3)))))
	out)

(defun upto :int (:int block)
	kept)

(defun place :int (:int block line row)
	(defq c (number-of block row))
	(if (<= c +full_head) (+ to (* (query-of block line) +full_out) c) -1))
