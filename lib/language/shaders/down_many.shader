;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the second half of each expert for all the tokens that want it, and after those
; of the one all have: what each gives is a part of the answer, +taken of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(definput :int bytes 0)
(definput :int scales 0)
(definput :int biases 0)
(definput :int shared_bytes 0)
(definput :int shared_scales 0)
(definput :int shared_biases 0)
(definput :int from 0)
(definput :int to 0)

(defproduct work +expert)

(defconst across (/ +wide +product_rows))

(defun whose :int (:int block)
	;-1 nobody's, and +experts the one all have, whose blocks are of the tokens as they come
	(defq one (/ block across))
	(if (< one +crowd_blocks) (- (int (elem-get work (+ crowd +crowd_whose one))) 1)
		(if (< (* (- one +crowd_blocks) +crowd_lines +picked) wants) +experts -1)))

(defun taken-of :int (:int block line)
	;which of all that the tokens have, +taken each, -1 none
	(defq one (/ block across) want 0)
	(cond
		((< one +crowd_blocks)
			(setq want (- (int (elem-get work (+ crowd +crowd_places (* one +crowd_lines) line))) 1))
			(if (>= want 0) (setq want (+ (* (/ want +picked) +taken) (mod want +picked)))))
		(:t (setq want (+ (* (- one +crowd_blocks) +crowd_lines) line))
			(setq want (if (< (* want +picked) wants) (+ (* want +taken) +picked) -1))))
	want)

(defun wanted :bool (:int block)
	(>= (whose block) 0))

(defun left :vec4 (:int block line k)
	(defq one (taken-of block line))
	(if (>= one 0) (work4 (+ from (* one +expert) k)) (vec4 0.0)))

(defun right :vec4 (:int block row k)
	(defq e (whose block) all_have (= e +experts)
		n (+ (* (+ (* (if all_have 0 e) +wide) (* (mod block across) +product_rows) row) +expert) k) at (/ n +group))
	(if all_have (+ (* (bytes4 (+ shared_bytes (/ n 4))) (half shared_scales at)) (vec4 (half shared_biases at)))
		(+ (* (bytes4 (+ bytes (/ n 4))) (half scales at)) (vec4 (half biases at)))))

(defun place :int (:int block line row)
	(defq one (taken-of block line))
	(if (>= one 0) (+ to (* (+ (* (/ one +taken) +wide) (* (mod block across) +product_rows) row) +taken) (mod one +taken)) -1))
