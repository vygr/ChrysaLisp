;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; an answer added to the streams of each token, to each as much as it takes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int parts 1)
(definput :int middle 0)
(definput :int to 0)

(defun main :void (:int i)
	;an index is a number of the answer, as its parts are added up the once for all the streams
	(defq token (/ i +wide) c (- i (* token +wide)) sum (parts-sum (+ from (* i parts)) parts))
	(for (s 0 +streams)
		(defq at (+ to (* token +streams_wide) (* s +wide) c))
		(elem-set work at (+ (elem-get work at) (* sum (elem-get work (+ middle (* token +mix_rows) +mix s)))))))
