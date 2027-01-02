;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the numbers of each want's token, in the order the wants are filed in
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(definput :int from 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq at (* i +run) want (filed +crowd_order (/ at +wide)) x (+ from (* (/ want +picked) +wide_apart) (mod at +wide)))
	(for (k 0 +run) (elem-set work (+ to at k) (elem-get work (+ x k)))))
