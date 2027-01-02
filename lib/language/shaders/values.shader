;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each query finds: the values by how much it is for the key of each, a
; part of those kept at a time, and after those how much that was in all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./seen.shader")

(definput :int from 0)
(definput :int tops 0)
;a whole number of fours
(definput :int kept 1)
(definput :int parts 1)
(definput :int values 0)
(definput :int to 0)

(defconst fours (/ +part 4))

(defun main :void (:int i)
	(defq line (/ i parts) n (* (- i (* line parts)) +part) one (/ line +full_out) c (- line (* one +full_out))
		token (/ one +full_heads) head (- one (* token +full_heads)) at (+ values (* (/ head +full_shared) +full_head) c) most -1e30f sum 0.0)
	(for (k 0 +kept_most)
		(when (>= k parts) (break))
		(setq most (max most (elem-get work (+ tops (* one parts) k)))))
	(for (k 0 fours)
		(defq place (+ n (* k 4)))
		(when (>= place kept) (break))
		;four places side by side are of four tokens side by side. One that is of no token has a score so low that it is
		;nothing, whatever is read for it
		(defq much (exp (- (work4 (+ from (* one kept) place)) (vec4 most))))
		(if (= c +full_head) (setq sum (+ sum (dot much (vec4 1.0))))
			(progn
				(defq which (+ at (* (max (seen token place) 0) +full_keys_wide)))
				(setq sum (+ sum (dot much (vec4 (elem-get state which) (elem-get state (+ which +full_keys_wide))
					(elem-get state (+ which (* 2 +full_keys_wide))) (elem-get state (+ which (* 3 +full_keys_wide))))))))))
	(elem-set work (+ to i) sum))
