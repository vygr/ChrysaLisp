;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the pieces of text round a token say, to each stream as far as it is for
; it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int rows 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +streams_wide) c (- i (* token +streams_wide)) stream (/ c +wide)
		g (/ (parts-sum (+ from (* (/ i +wide) 8)) 8) (sqrt (float +wide))) much (sqrt (max (abs g) 1e-6f)))
	(elem-set work (+ to i) (* (sigmoid (if (< g 0.0) (- much) (if (> g 0.0) much 0.0)))
		(elem-get work (+ rows (* token +piece_rows) +piece_value (- c (* stream +wide)))))))
