;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a full attention's queries and keys, each head of them brought to the one
; size and turned by where its token is, the queries to be asked now, the keys
; kept, and its values kept as they are
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int ask_much 0)
(definput :int key_much 0)
;how many tokens are kept from before, and where the keys and the values are
(definput :int past 0)
(definput :int keys 0)
(definput :int values 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i +full_head) c (- i (* one +full_head)) token (/ one (+ +full_heads +full_keys +full_keys))
		head (- one (* token (+ +full_heads +full_keys +full_keys))) rows (+ from (* token +full_rows)) place (+ past token))
	(cond
		((>= head (+ +full_heads +full_keys))
			(defq d (+ (* (- head +full_heads +full_keys) +full_head) c))
			(elem-set state (+ values (* place +full_keys_wide) d) (elem-get work (+ rows +full_value d))))
		(:t (defq ask (< head +full_heads) key (- head +full_heads)
				at (+ rows (if ask (* head 2 +full_head) (+ +full_key (* key +full_head)))) much (if ask ask_much key_much) sum 0.0)
			(for (k 0 64)
				(defq four (work4 (+ at (* k 4))))
				(setq sum (+ sum (dot four four))))
			(defq size (under-root (/ sum (float +full_head))) x (* (elem-get work (+ at c)) size (+ 1.0 (half much c))))
			(when (< c (* 2 +full_turned))
				(defq other (other-of c))
				(setq x (turned x (* (elem-get work (+ at other)) size (+ 1.0 (half much other))) c (float place))))
			(if ask (elem-set work (+ to (* (+ (* token +full_heads) head) +full_head) c) x)
				(elem-set state (+ keys (* place +full_keys_wide) (* key +full_head) c) x)))))
