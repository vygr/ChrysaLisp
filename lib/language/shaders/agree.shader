;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how far the pieces of text round a token are for each of its streams, a part
; of each at a time
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int with 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq at (+ (* i +part) (* (/ i +parts_most) +gap)) sum 0.0)
	(for (k 0 64)
		(setq sum (+ sum (dot (work4 (+ from at)) (work4 (+ with at)))) at (+ at 4)))
	(elem-set work (+ to i) sum))
