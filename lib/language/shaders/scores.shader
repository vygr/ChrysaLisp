;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much each query is for each key that it looks at, and none for a place
; that is of no token
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

(definput :int from 0)
;how many places there are
(definput :int kept 1)
(definput :int keys 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i kept) token (/ one +full_heads) head (- one (* token +full_heads)) n (seen token (- i (* one kept))) sum 0.0
		x (+ from (* one +full_head)) y (+ keys (* n +full_keys_wide) (* (/ head +full_shared) +full_head)))
	(cond
		((< n 0) (setq sum -1e30f))
		(:t (for (k 0 64)
				(setq sum (+ sum (dot (work4 x) (vec4 (elem-get state y) (elem-get state (+ y 1)) (elem-get state (+ y 2)) (elem-get state (+ y 3)))))
					x (+ x 4) y (+ y 4)))
			(setq sum (/ sum (sqrt (float +full_head))))))
	(elem-set work (+ to i) sum))
