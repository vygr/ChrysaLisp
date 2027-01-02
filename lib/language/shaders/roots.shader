;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each stream of each token is to be multiplied by to be of the one size,
; by the squares that ./squares.shader added up
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int to 0)

(defun main :void (:int i)
	(elem-set work (+ to i) (under-root (/ (parts-sum (+ from (* i 8)) 8) (float +wide)))))
