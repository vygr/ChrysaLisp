;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a linear attention of many tokens, as ./delta.shader has it of a few: so many
; of them at a time, +delta_some, whose work on what is kept is products.
;
; With s what a column keeps before them, token t lets go of all but g of it and
; adds c times its key, c = b (v - g k.s) as s is by then, and finds q.s after.
; So s by then is s times all the g so far, and the c and keys of those before,
; each times the g after it. How much each key and query meets each key is the
; same for all the columns of a head, so the c of all of them are a matrix of its
; own by v - g k.s with the s before them all: ./delta_solve.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int tokens 1)
;the queries and the keys
(definput :int units 0)
;of each so many tokens: how much each key meets each key, and then each query, for each head of keys
(definput :int meets 0)
;what a head keeps of a token, puts right, has kept since the first of them, and keeps of it to the last
(definput :int gates 0)
;for each token of a head how much of each before it is there, as it meets its key, and then its query
(definput :int near 0)
;and what of each token's and those before it goes to what a token adds
(definput :int solved 0)
(defconst key_heads (/ +keys_wide +head) value_heads (/ +heads_wide +head) twice (* 2 +delta_some)
	gate_size 4)

(defun gate :float (:int which t what)
	;of a head of some of them
	(elem-get work (+ gates (* (+ (* which +delta_some) t) gate_size) what)))

(defun gate4 :vec4 (:int which t what)
	(vec4 (gate which t what) (gate which (+ t 1) what) (gate which (+ t 2) what) (gate which (+ t 3) what)))

(defun unit-at :int (:int token key_head row)
	;where the key of a token is, or after those of so many its query
	(+ units (* (+ token (logand row (- +delta_some 1))) +heads_wide) (* key_head +head) (if (< row +delta_some) +keys_wide 0)))
