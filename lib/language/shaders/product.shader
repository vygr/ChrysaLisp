;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a matrix of bytes by the vectors of many tokens
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./matrix.shader")

(defproduct work +wide)

(defun left :vec4 (:int block line k)
	(defq token (token-of block line))
	(if (< token tokens) (work4 (+ from (* token stride) (* (cut-of block) +wide) k)) (vec4 0.0)))

(defun right :vec4 (:int block row k)
	(defq one (row-of block row) n (+ (* (+ (* one cuts) (cut-of block)) +wide) k) at (/ n +group))
	(if (< one rows) (+ (* (bytes4 (+ bytes (/ n 4))) (half scales at)) (vec4 (half biases at))) (vec4 0.0)))
