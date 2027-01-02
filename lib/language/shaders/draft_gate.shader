;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the drafter's gate lets through
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int parts 1)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +draft_gate) c (- i (* token +draft_gate)) at (+ from (* (+ (* token 2 +draft_gate) c) parts)))
	(elem-set work (+ to (* token +draft_gate_apart) c) (* (silu (parts-sum at parts)) (parts-sum (+ at (* +draft_gate parts)) parts))))
