;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes by a vector, for each of many tokens: an index for each
; part of each row of each, +part. What a byte stands for is scale * byte +
; bias, those of its group, +group
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int groups 32)
(definput :int rows 2048)
;where the vectors are, and how far from one to the next
(definput :int from 0)
(definput :int stride 2048)
(definput :int to 0)

(defun main :void (:int i)
	(defq parts (/ groups +part_groups) line (/ i parts) part (- i (* line parts)) token (/ line rows)
		row (- line (* token rows)) at (+ (* row groups) (* part +part_groups)))
	(elem-set work (+ to i) (groups-dot (+ bytes (* at +group_ints)) (+ scales (>> at 1)) (+ biases (>> at 1))
		(+ from (* token stride) (* part +part)) +part_groups)))
