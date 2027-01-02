;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each stream of each token brought to the one size, by what ./squares.shader
; found, and each number of it by a weight
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int stride 8192)
(definput :int squares 0)
(definput :int much 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +streams_wide) c (- i (* token +streams_wide)) stream (/ i +wide))
	(elem-set work (+ to i) (* (elem-get work (+ from (* token stride) c))
		(under-root (/ (parts-sum (+ squares (* stream 8)) 8) (float +wide))) (+ 1.0 (half much c)))))
