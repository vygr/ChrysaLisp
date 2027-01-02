;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the first half of each expert that a token has: its gate, then what the gate
; is to let through, a part of a row an index
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int gate_bytes 0)
(definput :int gate_scales 0)
(definput :int gate_biases 0)
(definput :int up_bytes 0)
(definput :int up_scales 0)
(definput :int up_biases 0)
(definput :int from 0)
(definput :int picks 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq line (/ i 8) part (- i (* line 8)) one (/ line (* 2 +expert)) c (- line (* one 2 +expert)) token (/ one +picked)
		e (int (elem-get work (+ picks (* token +pick_size) (- one (* token +picked)))))
		row (if (< c +expert) c (- c +expert)) at (+ (* (+ (* e +expert) row) 32) (* part +part_groups))
		x (+ from (* token +wide) (* part +part)) ints (* at +group_ints) halves (>> at 1))
	(elem-set work (+ to i) (if (< c +expert)
		(groups-dot (+ gate_bytes ints) (+ gate_scales halves) (+ gate_biases halves) x +part_groups)
		(groups-dot (+ up_bytes ints) (+ up_scales halves) (+ up_biases halves) x +part_groups))))
