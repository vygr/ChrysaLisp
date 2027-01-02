;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what a layer of the drafter asks, and the keys and the values of its tokens,
; which are kept: each head of an ask or a key to the one size and turned
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
;how many of a token's heads ask, none if it is only to be looked at
(definput :int asks 0)
(definput :int ask_much 0)
(definput :int key_much 0)
;how many tokens are kept from before, and where the keys and the values are
(definput :int past 0)
(definput :int keys 0)
(definput :int values 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq all (+ asks +draft_keys +draft_keys) one (/ i +draft_head) c (- i (* one +draft_head)) token (/ one all) head (- one (* token all))
		at (+ from (* one +draft_head)) place (+ past token) key (- head asks))
	(cond
		((>= key +draft_keys)
			(elem-set state (+ values (* place +draft_keys_wide) (* (- key +draft_keys) +draft_head) c) (elem-get work (+ at c))))
		(:t (defq much (if (< key 0) ask_much key_much) sum 0.0 other (rest-of c +draft_turned))
			(for (k 0 32)
				(defq four (work4 (+ at (* k 4))))
				(setq sum (+ sum (dot four four))))
			(defq size (under-root (/ sum (float +draft_head))) x (turned-by (* (elem-get work (+ at c)) size (half much c))
				(* (elem-get work (+ at other)) size (half much other)) c +draft_turned (float place)))
			(if (< key 0) (elem-set work (+ to (* (+ (* token asks) head) +draft_head) c) x)
				(elem-set state (+ keys (* place +draft_keys_wide) (* key +draft_head) c) x)))))
