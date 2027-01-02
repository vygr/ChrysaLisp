;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what is kept of a talk put by as it is, or had back: numbers of the one
; buffer copied to the other
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int back 0)
(definput :int from 0)
(definput :int to 0)

(defun main :void (:int i)
	(if (= back 1) (elem-set state (+ to i) (elem-get work (+ from i))) (elem-set work (+ to i) (elem-get state (+ from i)))))
