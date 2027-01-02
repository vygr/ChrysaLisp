;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each head of a guess finds, a part of the places at a time, and last how
; much it looked at in all, as ./values.shader of the big model
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int tops 0)
(definput :int kept 1)
(definput :int first 0)
(definput :int parts 1)
(definput :int values 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq line (/ i parts) n (* (- i (* line parts)) +part) one (/ line +draft_out) c (- line (* one +draft_out))
		head (mod one +draft_heads) at (+ values (* (/ head +draft_shared) +draft_head) c) most -1e30f sum 0.0)
	(for (k 0 +kept_most)
		(when (>= k parts) (break))
		(setq most (max most (elem-get work (+ tops (* one parts) k)))))
	(for (k 0 +part)
		(when (>= (+ n k) kept) (break))
		(defq much (exp (- (elem-get work (+ from (* one kept) n k)) most)))
		(setq sum (+ sum (if (= c +draft_head) much (* much (elem-get state (+ at (* (+ first n k) +draft_keys_wide))))))))
	(elem-set work (+ to i) sum))
