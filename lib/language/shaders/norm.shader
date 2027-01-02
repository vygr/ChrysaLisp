;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each stream of each token brought to the one size, by the squares that
; ./squares.shader added up, and each number of it by a weight
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int stride 8192)
(definput :int squares 0)
(definput :int much 0)
(definput :int to 0)
;how wide what has a size of its own for each number is, and what is added to that
(definput :int wide 8192)
(definput :float plus 1.0)

(defun main :void (:int i)
	;a run of them to an index, as what one by itself costs is mostly the starting of it
	(defq at (* i +run) token (/ at wide) c (- at (* token wide)) x (+ from (* token stride) c)
		size (under-root (/ (parts-sum (+ squares (* (/ at +wide) +size_parts)) +size_parts) (float +wide))))
	(for (k 0 +run)
		(elem-set work (+ to at k) (* (elem-get work (+ x k)) size (+ plus (half much (+ c k)))))))
