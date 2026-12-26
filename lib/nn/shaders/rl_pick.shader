;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; rows picked out of many, as if at random, to be a batch, ../rl_gpu.inc:
; the row of a place is that place times a number with no factor of how many
; there are, so each is picked the once. An index for each number of each row
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer rows :float :read)
(defbuffer batch :float :write)
(definput :int wide 1)
;where in the order it starts, how many rows there are, and the number
(definput :int from 0)
(definput :int many 1)
(definput :int by 1)

(defun main :void (:int i)
	(defq s (/ i wide) at (* (+ from s) by) row (- at (* many (/ at many))))
	(elem-set batch i (elem-get rows (+ (* row wide) (- i (* s wide))))))
