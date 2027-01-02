;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each query finds: the values by how much it is for the key of each, a
; part of those kept at a time, and after those how much that was in all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

(definput :int from 0)
(definput :int tops 0)
(definput :int kept 1)
(definput :int parts 1)
(definput :int values 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq line (/ i parts) n (* (- i (* line parts)) +part) one (/ line +full_out) c (- line (* one +full_out))
		token (/ one +full_heads) head (- one (* token +full_heads)) at (+ values (* (/ head +full_shared) +full_head) c) most -1e30f sum 0.0)
	(for (k 0 +kept_most)
		(when (>= k parts) (break))
		(setq most (max most (elem-get work (+ tops (* one parts) k)))))
	(for (k 0 +part)
		(when (>= (+ n k) kept) (break))
		(defq which (seen token (+ n k)))
		(when (>= which 0)
			(defq much (exp (- (elem-get work (+ from (* one kept) n k)) most)))
			(setq sum (+ sum (if (= c +full_head) much (* much (elem-get state (+ at (* which +full_keys_wide)))))))))
	(elem-set work (+ to i) sum))
