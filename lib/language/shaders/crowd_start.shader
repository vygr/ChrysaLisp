;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the first block of each expert, after those of the ones before it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq at 0)
	(for (e 0 +experts)
		(when (>= e i) (break))
		(setq at (+ at (/ (+ (int (elem-get work (+ crowd e))) (- +crowd_lines 1)) +crowd_lines))))
	(elem-set work (+ crowd +experts i) (float at)))
