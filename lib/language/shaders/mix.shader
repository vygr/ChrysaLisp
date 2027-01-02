;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the streams of each token made one: each number of each counts as much as
; the middle of the mix says it does, ./product_mix.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;how much each counts, and the streams
(definput :int gates 0)
(definput :int from 0)
(definput :int to 0)
;and how far from a token's to the next
(definput :int apart 2048)

(defun main :void (:int i)
	(defq token (/ i +wide) c (- i (* token +wide)) sum 0.0)
	(for (s 0 +streams)
		(defq at (+ (* token +streams_wide) (* s +wide) c))
		(setq sum (+ sum (* (elem-get work (+ from at (* token +gap))) (sigmoid (elem-get work (+ gates at)))))))
	(elem-set work (+ to (* token apart) c) (/ sum (float +streams))))
