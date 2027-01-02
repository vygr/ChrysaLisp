;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the streams of each token made one: each number of each counts as much as
; the middle of the mix says it does
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
;the middle, how far from a token's to the next, and the streams
(definput :int middle 0)
(definput :int stride 260)
(definput :int from 0)
(definput :int to 0)
;and how far from a token's to the next
(definput :int apart 2048)

(defun main :void (:int i)
	(defq token (/ i +wide) c (- i (* token +wide)) sum 0.0)
	(for (s 0 +streams)
		(defq row (+ (* s +wide) c) at (* row +part_groups))
		(setq sum (+ sum (* (elem-get work (+ from (* token +streams_wide) row))
			(sigmoid (groups-dot (+ bytes (* at +group_ints)) (+ scales (>> at 1)) (+ biases (>> at 1))
				(+ middle (* token stride)) +part_groups))))))
	(elem-set work (+ to (* token apart) c) (/ sum (float +streams))))
