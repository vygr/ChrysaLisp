;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the first half of each expert for all the tokens that want it: its gate, then
; what the gate is to let through, a row's whole sum
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(definput :int gate_bytes 0)
(definput :int gate_scales 0)
(definput :int gate_biases 0)
(definput :int up_bytes 0)
(definput :int up_scales 0)
(definput :int up_biases 0)
(definput :int from 0)
(definput :int to 0)

(defproduct work +wide)

;how many blocks there are across the rows of both
(defconst across (/ (* 2 +expert) +product_rows))

(defun whose :int (:int block)
	(- (int (elem-get work (+ crowd +crowd_whose (/ block across)))) 1))

(defun want-of :int (:int block line)
	(- (int (elem-get work (+ crowd +crowd_places (* (/ block across) +crowd_lines) line))) 1))

(defun wanted :bool (:int block)
	(>= (whose block) 0))

(defun left :vec4 (:int block line k)
	(defq want (want-of block line))
	(if (>= want 0) (work4 (+ from (* (/ want +picked) +wide) k)) (vec4 0.0)))

(defun right :vec4 (:int block row k)
	(defq c (+ (* (mod block across) +product_rows) row) gate (< c +expert)
		n (+ (* (+ (* (whose block) +expert) (if gate c (- c +expert))) +wide) k) at (/ n +group))
	(if gate (+ (* (bytes4 (+ gate_bytes (/ n 4))) (half gate_scales at)) (vec4 (half gate_biases at)))
		(+ (* (bytes4 (+ up_bytes (/ n 4))) (half up_scales at)) (vec4 (half up_biases at)))))

(defun place :int (:int block line row)
	(defq want (want-of block line))
	(if (>= want 0) (+ to (* want 2 +expert) (* (mod block across) +product_rows) row) -1))
