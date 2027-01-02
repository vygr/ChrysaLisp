;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a linear attention: what each head knows is a matrix, its keys by its
; values. A token lets go of some of it, then what its key finds there is put
; right toward its value, and its query is asked of it.
;
; A column of the matrix has nothing to do with the others, so an index is a
; column of a head, and goes through all the tokens
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int tokens 1)
;the rows' parts, the values, the queries and the keys, and how much is let go of
(definput :int from 0)
(definput :int parts 1)
(definput :int values 0)
(definput :int units 0)
(definput :int rate 0)
(definput :int lean 0)
(definput :int kept 0)
(definput :int to 0)

(defconst fours (/ +head 4))

(defun state4 :vec4 (:int at)
	(vec4 (elem-get state at) (elem-get state (+ at 1)) (elem-get state (+ at 2)) (elem-get state (+ at 3))))

(defun main :void (:int i)
	(defq head (/ i +head) column (+ kept (* i +head)) key_head (* (/ head 2) +head) found 0.0)
	(for (k 0 fours) (setq found (+ found (dot (state4 (+ column (* k 4))) (work4 (+ units key_head +keys_wide (* k 4)))))))
	(for (t 0 +tokens_most)
		(when (>= t tokens) (break))
		(defq rows (+ from (* t +delta_rows parts)) units_at (+ units (* t +heads_wide) key_head)
			;the one after this, whose key is asked of the column in the same go as this one changes it
			next (if (< (+ t 1) tokens) (+ units_at +heads_wide) units_at)
			a (+ (parts-sum (+ rows (* (+ +delta_forget head) parts)) parts) (half lean head))
			soft (if (> a 0.0) (+ a (log (+ 1.0 (exp (- a))))) (log (+ 1.0 (exp a))))
			keep (exp (- (* (exp (half rate head)) soft)))
			much (sigmoid (parts-sum (+ rows (* (+ +delta_write head) parts)) parts))
			change (* much (- (elem-get work (+ values (* t +streams_wide) +heads_wide i)) (* found keep))) out 0.0)
		(setq found 0.0)
		(for (k 0 fours)
			(defq at (+ column (* k 4)) now (+ (* keep (state4 at)) (* change (work4 (+ units_at +keys_wide (* k 4))))))
			(elem-set state at (:x now))
			(elem-set state (+ at 1) (:y now))
			(elem-set state (+ at 2) (:z now))
			(elem-set state (+ at 3) (:w now))
			(setq out (+ out (dot now (work4 (+ units_at (* k 4))))) found (+ found (dot now (work4 (+ next +keys_wide (* k 4)))))))
		(elem-set work (+ to (* t +heads_wide) i) out)))
