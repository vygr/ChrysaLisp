;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the squares of the streams of each token added up, a part of each at a time
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int stride 8192)
(definput :int to 0)
(defconst parts (* +streams +size_parts) fours (/ +wide +size_parts 4))

(defun main :void (:int i)
	(defq token (/ i parts) at (+ from (* token stride) (* (- i (* token parts)) (* fours 4))) sum 0.0)
	(for (k 0 fours)
		(defq four (work4 at))
		(setq sum (+ sum (dot four four)) at (+ at 4)))
	(elem-set work (+ to i) sum))
