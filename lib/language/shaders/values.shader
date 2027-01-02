;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each query finds: the queries of a token that share a key are the lines,
; what the values of that key are the rows, and after those how much it looked at
; in all. The places are cut in parts of +row_part, which are to be added up
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

;how much each query looks at each place, and the most of each
(definput :int from 0)
(definput :int tops 0)
;a whole number of fours
(definput :int kept 1)
(definput :int values 0)
(definput :int to 0)

(defproduct work +row_part)

;how many parts there are, and how many blocks across the values
(definput :int cuts 1)
(defconst across (/ (+ +full_out (- +product_rows 1)) +product_rows))

(defun query-of :int (:int block line)
	(+ (* (/ block (* across cuts)) +full_shared) line))

(defun number-of :int (:int block row)
	(+ (* (mod (/ block cuts) across) +product_rows) row))

(defun place-at :int (:int block k)
	(+ (* (mod block cuts) +row_part) k))

(defun left :vec4 (:int block line k)
	;a product goes on past (upto) to a whole step of its own, where the scores are another query's
	(defq one (query-of block line) n (place-at block k) out (vec4 0.0))
	(if (< n kept) (setq out (exp (- (work4 (+ from (* one kept) n)) (vec4 (elem-get work (+ tops one)))))))
	out)

(defun value-at :float (:int at token place)
	(elem-get state (+ at (* (max (seen token place) 0) +full_keys_wide))))

(defun right :vec4 (:int block row k)
	(defq n (place-at block k) c (number-of block row) one (/ block (* across cuts)) token (/ one +full_keys) out (vec4 1.0)
		at (+ values (* (mod one +full_keys) +full_head) c))
	(if (< c +full_head) (setq out (vec4 (value-at at token n) (value-at at token (+ n 1)) (value-at at token (+ n 2)) (value-at at token (+ n 3)))))
	out)

(defun upto :int (:int block)
	(- kept (* (mod block cuts) +row_part)))

(defun place :int (:int block line row)
	(defq c (number-of block row))
	(if (<= c +full_head) (+ to (* (+ (* (query-of block line) +full_out) c) cuts) (mod block cuts)) -1))
