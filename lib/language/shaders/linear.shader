;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes by the vector of the one token: a part of a row,
; +row_groups of its groups, an index, along each row as the bytes are in
; memory. What a byte stands for is scale * byte + bias, those of its group
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int from 0)
;how many parts a row is in
(definput :int parts 4)
(definput :int to 0)

(defun main :void (:int i)
	(defq at (* i +row_groups) v (+ bytes (* at +group_ints)) x (+ from (* (mod i parts) +row_part)) sum 0.0)
	(for (g 0 +row_groups)
		(defq much (* (half scales (+ at g)) 255.0) lean (vec4 (half biases (+ at g))))
		(for (k 0 +group_ints)
			(defq n (+ (* g +group_ints) k))
			(setq sum (+ sum (dot (+ (* (unpack-unorm (elem-get weights (+ v n))) much) lean) (work4 (+ x (* n 4))))))))
	(elem-set work (+ to i) sum))
