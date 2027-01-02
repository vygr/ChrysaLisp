;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much each head of a guess looks at each place, of those kept and of the
; guess itself up to its own
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
;how many places there are, the first of them, and how many are kept
(definput :int kept 1)
(definput :int first 0)
(definput :int past 0)
(definput :int keys 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i kept) token (/ one +draft_heads) head (- one (* token +draft_heads)) place (+ first (- i (* one kept))) sum -1e30f)
	(when (<= place (+ past token))
		(defq x (+ from (* one +draft_head)) y (+ keys (* place +draft_keys_wide) (* (/ head +draft_shared) +draft_head)))
		(setq sum 0.0)
		(for (k 0 32)
			(setq sum (+ sum (dot (work4 x) (vec4 (elem-get state y) (elem-get state (+ y 1)) (elem-get state (+ y 2)) (elem-get state (+ y 3)))))
				x (+ x 4) y (+ y 4)))
		(setq sum (/ sum (sqrt (float +draft_head)))))
	(elem-set work (+ to i) sum))
