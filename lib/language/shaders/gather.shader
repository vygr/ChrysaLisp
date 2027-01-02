;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what rows give, their parts added up. Of a mix of the streams, how each
; number of its middle counts, and after those how much of an answer each
; stream is to take
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int parts 1)
(definput :int rows 2048)
(definput :int mixes 0)
(definput :int to 0)
;how much further apart the tokens are to be than their rows
(definput :int gap 0)

(defun main :void (:int i)
	(defq sum (parts-sum (+ from (* i parts)) parts))
	(when (= mixes 1)
		(setq sum (/ sum (float +streams)))
		(if (< (- i (* (/ i rows) rows)) +mix) (setq sum (silu sum)) (setq sum (* 2.0 (sigmoid sum)))))
	(elem-set work (+ to i (* (/ i rows) gap)) sum))
