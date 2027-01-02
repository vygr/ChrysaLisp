;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; an answer added to the streams of each token, to each as much as it takes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int parts 8)
(definput :int middle 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +streams_wide) c (- i (* token +streams_wide)) s (/ c +wide) d (- c (* s +wide)))
	(elem-set work (+ to i) (+ (elem-get work (+ to i))
		(* (parts-sum (+ from (* (+ (* token +wide) d) parts)) parts)
			(elem-get work (+ middle (* token +mix_rows) +mix s))))))
