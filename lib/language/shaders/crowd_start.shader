;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; where the first want of each expert is, and its first block, after those of the
; experts before it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq at 0 block 0)
	(for (e 0 +experts)
		(when (>= e i) (break))
		(defq all (filed +crowd_all e))
		(setq at (+ at all) block (+ block (/ (+ all (- +crowd_lines 1)) +crowd_lines))))
	(elem-set work (+ crowd +crowd_at i) (float at))
	(elem-set work (+ crowd +crowd_block i) (float block)))
