;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a dense layer forward over a batch, a = act(b + W x), W a row for each
; output. An index for each output of each sample, the batch row by row
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/consts.inc")

(defbuffer x :float :read)
(defbuffer w :float :read)
(defbuffer b :float :read)
(defbuffer a :float :write)
(definput :int ins 784)
(definput :int outs 128)
;the activation, a +nn_act, a ReLU if not given
(definput :int act 1)
;where in x the batch starts
(definput :int x_from 0)
(defconst max_ins 8192)

(defun main :void (:int i)
	(defq s (/ i outs) j (- i (* s outs)) xr (+ x_from (* s ins)) wr (* j ins) acc (elem-get b j))
	(for (k 0 max_ins)
		(when (>= k ins) (break))
		(setq acc (+ acc (* (elem-get w (+ wr k)) (elem-get x (+ xr k))))))
	(cond
		((= act +nn_act_relu) (when (< acc 0.0) (setq acc 0.0)))
		((= act +nn_act_sigmoid) (setq acc (/ 1.0 (+ 1.0 (exp (- acc))))))
		((= act +nn_act_tanh) (setq acc (tanh acc))))
	(elem-set a i acc))
