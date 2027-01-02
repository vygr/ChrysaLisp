;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; rows of a matrix of bytes as numbers, for each of many: those that are asked
; for, a token's own, or if none are, each in its turn. An index for each
; number, each row so many times over, one after another
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int groups 32)
;where the rows that are asked for are, -1 none
(definput :int ids -1)
(definput :int copies 1)
(definput :int to 0)

(defun main :void (:int i)
	(defq wide (* groups +group) one (/ i wide) c (- i (* one wide)) which (/ one copies))
	(defq row (if (< ids 0) which (int (elem-get work (+ ids which)))) g (/ c +group) part (+ (* row groups) g)
		four (bytes4 (+ bytes (* row groups +group_ints) (/ c 4))) k (logand c 3)
		byte (cond ((= k 0) (:x four)) ((= k 1) (:y four)) ((= k 2) (:z four)) (:t (:w four))))
	(elem-set work (+ to i) (+ (* (half scales part) byte) (half biases part))))
