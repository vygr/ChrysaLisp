;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each stream of each token brought to the one size, by what ./roots.shader
; found, and each number of it by a weight
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int stride 8192)
(definput :int roots 0)
(definput :int much 0)
(definput :int to 0)

(defun main :void (:int i)
	;a run of them to an index, as what one by itself costs is mostly the starting of it
	(defq at (* i +run) token (/ at +streams_wide) c (- at (* token +streams_wide)) size (elem-get work (+ roots (/ at +wide)))
		x (+ from (* token stride) c))
	(for (k 0 +run)
		(elem-set work (+ to at k) (* (elem-get work (+ x k)) size (+ 1.0 (half much (+ c k)))))))
