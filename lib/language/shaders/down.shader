;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the second half of each expert that a token has, and of the one all have, a
; part of a row an index: what each gives is added up with the rest
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int shared_bytes 0)
(definput :int shared_scales 0)
(definput :int shared_biases 0)
(definput :int from 0)
(definput :int picks 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq line (/ i +taken_parts) part (- i (* line +taken_parts)) token (/ line +wide) row (- line (* token +wide))
		k (/ part +expert_parts) x (+ from (* (+ (* token +taken) k) +expert) (* (- part (* k +expert_parts)) +part)))
	(if (< k +picked) (setq row (+ row (* (int (elem-get work (+ picks (* token +pick_size) k))) +wide))))
	(defq at (+ (* row 8) (* (- part (* k +expert_parts)) +part_groups)) ints (* at +group_ints) halves (>> at 1))
	(elem-set work (+ to i) (if (< k +picked)
		(groups-dot (+ bytes ints) (+ scales halves) (+ biases halves) x +part_groups)
		(groups-dot (+ shared_bytes ints) (+ shared_scales halves) (+ shared_biases halves) x +part_groups))))
