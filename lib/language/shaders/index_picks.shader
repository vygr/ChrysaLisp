;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the groups of tokens that are most for a token, as many as there may be, the
; most of them first, by how many are more than each, ./index_more.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;how much each is, and the parts of how many are more
(definput :int from 0)
(definput :int more 0)
(definput :int parts 1)
(definput :int groups 1)
(definput :int picks 512)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i groups) group (- i (* token groups)) before (int (parts-sum (+ more (* i parts)) parts)))
	;one that was not whole yet is less than none
	(if (and (>= (elem-get work (+ from i)) 0.0) (< before picks)) (elem-set work (+ to (* token picks) before) (float group))))
