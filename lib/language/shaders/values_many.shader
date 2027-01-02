;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each query finds, for many tokens that all look at the same places,
; which are the tokens as they come: a head's queries are the lines, what the
; values of its key are the rows, and after those how much it looked at in all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;how much each query looks at each place, and the most of each
(definput :int from 0)
(definput :int tops 0)
(definput :int tokens 1)
(definput :int kept 1)
(definput :int values 0)
(definput :int to 0)

(defproduct work +places_most)

;how many blocks there are across the values
(defconst across (/ (+ +full_out (- +product_rows 1)) +product_rows))

(defun head-of :int (:int block)
	(mod (/ block across) +full_heads))

(defun query-of :int (:int block line)
	;one of the queries of all the tokens, -1 none
	(defq token (+ (* (/ block (* across +full_heads)) +product_lines) line))
	(if (< token tokens) (+ (* token +full_heads) (head-of block)) -1))

(defun left :vec4 (:int block line k)
	(defq one (query-of block line) much (vec4 0.0))
	(when (and (>= one 0) (< k kept))
		(setq much (exp (- (work4 (+ from (* one kept) k)) (vec4 (elem-get work (+ tops one))))))
		;a place past the last is nothing, whatever is after it
		(if (>= (+ k 1) kept) (setq (:y much) 0.0))
		(if (>= (+ k 2) kept) (setq (:z much) 0.0))
		(if (>= (+ k 3) kept) (setq (:w much) 0.0)))
	much)

(defun right :vec4 (:int block row k)
	(defq c (+ (* (mod block across) +product_rows) row) at (+ values (* (/ (head-of block) +full_shared) +full_head) c) out (vec4 1.0))
	(cond
		((or (> c +full_head) (>= k kept)) (setq out (vec4 0.0)))
		((< c +full_head)
			(setq out (vec4 (elem-get state (+ at (* k +full_keys_wide))) (elem-get state (+ at (* (+ k 1) +full_keys_wide)))
				(elem-get state (+ at (* (+ k 2) +full_keys_wide))) (elem-get state (+ at (* (+ k 3) +full_keys_wide)))))))
	out)

(defun place :int (:int block line row)
	(defq one (query-of block line) c (+ (* (mod block across) +product_rows) row))
	(if (and (>= one 0) (<= c +full_head)) (+ to (* one +full_out) c) -1))
