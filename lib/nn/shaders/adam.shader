;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a dense layer's weights and biases moved a step of Adam, ../adam.inc, down
; their gradients over a batch, each where it is. An index for each weight,
; and then each bias. With no inputs it is only biases, any row of numbers
; whose error is known for each of a batch
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer dz :float :read)
(defbuffer x :float :read)
(defbuffer w :float :write)
(defbuffer b :float :write)
;the means of the gradients lately and of their squares, weights then biases
(defbuffer means :float :write)
(defbuffer squares :float :write)
(definput :int ins 1)
(definput :int outs 1)
(definput :int batch 1)
;one over the batch, the rate over one less beta1 to the step, and one over
;one less beta2 to the step
(definput :float share 1.0)
(definput :float rate 0.0003)
(definput :float unsquash 1.0)
;the least and the most they may be
(definput :float least -30000.0)
(definput :float most 30000.0)
(defconst max_batch 65536 beta1 "0.9" beta2 "0.999" root_least "0.00000001")

(defun stepped :float (:int i :float v g)
	(defq mean (+ (* beta1 (elem-get means i)) (* (- 1.0 beta1) g)) square (+ (* beta2 (elem-get squares i)) (* (- 1.0 beta2) g g)))
	(elem-set means i mean)
	(elem-set squares i square)
	(clamp (- v (/ (* rate mean) (+ (sqrt (* square unsquash)) root_least))) least most))

(defun main :void (:int i)
	(defq nw (* outs ins) g 0.0)
	(if (< i nw)
		(progn
			(defq j (/ i ins) k (- i (* j ins)))
			(for (s 0 max_batch)
				(when (>= s batch) (break))
				(setq g (+ g (* (elem-get dz (+ (* s outs) j)) (elem-get x (+ (* s ins) k))))))
			(elem-set w i (stepped i (elem-get w i) (* g share))))
		(progn
			(defq j (- i nw))
			(for (s 0 max_batch)
				(when (>= s batch) (break))
				(setq g (+ g (elem-get dz (+ (* s outs) j)))))
			(elem-set b j (stepped i (elem-get b j) (* g share))))))
