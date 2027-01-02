;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lists of ./best.shader with nothing in them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int to 0)

(defun main :void (:int i)
	(elem-set work (+ to i) (if (< (mod i +best_two) +best) -1e30f -1.0)))
