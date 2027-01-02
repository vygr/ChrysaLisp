;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each pick put in a place of a block of its expert, by how many before it want
; the same one
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq e (pick-of i) before 0)
	(for (n 0 +wants_most)
		(when (>= n i) (break))
		(if (= (pick-of n) e) (setq before (+ before 1))))
	(defq block (+ (int (elem-get work (+ crowd +experts e))) (/ before +crowd_lines)))
	;whose it is, one more as 0 is nobody's
	(if (= (mod before +crowd_lines) 0) (elem-set work (+ crowd +crowd_whose block) (float (+ e 1))))
	(elem-set work (+ crowd +crowd_places (* block +crowd_lines) (mod before +crowd_lines)) (float (+ i 1))))
