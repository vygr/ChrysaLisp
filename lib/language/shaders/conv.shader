;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a linear attention's query, key and value, each number of them from those of
; it of the last few tokens. An index for each number, which goes through the
; tokens, and keeps the last of them for those to come
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int tokens 1)
(definput :int from 0)
(definput :int parts 1)
(definput :int taps 0)
;where what is kept is in the state
(definput :int kept 0)
(definput :int to 0)

(defun was :float (:int c t)
	;the number as it is of a token, of those before these if it is less than 0
	(if (< t 0) (elem-get state (+ kept (* c +back) +back t))
		(parts-sum (+ from (* (+ (* t +delta_rows) c) parts)) parts)))

(defun main :void (:int i)
	(for (t 0 +tokens_most)
		(when (>= t tokens) (break))
		(defq sum 0.0)
		(for (k 0 4) (setq sum (+ sum (* (half taps (+ (* i 4) k)) (was i (+ (- t +back) k))))))
		(elem-set work (+ to (* t +streams_wide) i) (silu sum)))
	(for (k 0 +back)
		(elem-set state (+ kept (* i +back) k) (was i (+ (- tokens +back) k)))))
