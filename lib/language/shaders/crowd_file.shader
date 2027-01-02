;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each want put in its place, by how many before it want the same expert
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun main :void (:int i)
	(defq e (pick-of i) mine (/ i slice_wants) before 0)
	(for (s 0 +crowd_slices)
		(when (>= s mine) (break))
		(setq before (+ before (filed (* s +experts) e))))
	(for (n 0 slice_wants)
		(when (>= (+ (* mine slice_wants) n) i) (break))
		(if (= (pick-of (+ (* mine slice_wants) n)) e) (setq before (+ before 1))))
	(defq at (+ (filed +crowd_at e) before) block (+ (filed +crowd_block e) (/ before +crowd_lines)))
	(when (= (mod before +crowd_lines) 0)
		(elem-set work (+ crowd +crowd_whose block) (float (+ e 1)))
		(elem-set work (+ crowd +crowd_first block) (float at)))
	(elem-set work (+ crowd +crowd_order at) (float i))
	(elem-set work (+ crowd +crowd_where i) (float at)))
