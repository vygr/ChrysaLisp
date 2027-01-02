;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each query found, all its parts, let through as far as its gate is open
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int parts 1)
(definput :int rows 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i +full_head) c (- i (* one +full_head)) token (/ one +full_heads) head (- one (* token +full_heads))
		at (+ from (* one +full_out parts)) sum 0.0 all 0.0)
	(for (k 0 +kept_most)
		(when (>= k parts) (break))
		(setq sum (+ sum (elem-get work (+ at (* c parts) k))) all (+ all (elem-get work (+ at (* +full_head parts) k)))))
	(elem-set work (+ to i (* token +gap)) (* (/ sum all)
		(sigmoid (elem-get work (+ rows (* token +full_rows) (* head 2 +full_head) +full_head c))))))
