;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the error of a dense layer's outputs taken back to its inputs, through
; its weights and the slope of the activation of the layer before, whose
; outputs a are those inputs. An index for each input of each sample
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/consts.inc")

(defbuffer dz :float :read)
(defbuffer w :float :read)
(defbuffer a :float :read)
(defbuffer dx :float :write)
(definput :int ins 128)
(definput :int outs 10)
;the activation of the layer before, a +nn_act, a ReLU if not given
(definput :int act 1)
(defconst max_outs 8192)

(defun main :void (:int i)
	(defq s (/ i ins) k (- i (* s ins)) zr (* s outs) acc 0.0 v (elem-get a i))
	(for (j 0 max_outs)
		(when (>= j outs) (break))
		(setq acc (+ acc (* (elem-get dz (+ zr j)) (elem-get w (+ (* j ins) k))))))
	(cond
		((= act +nn_act_relu) (when (<= v 0.0) (setq acc 0.0)))
		((= act +nn_act_sigmoid) (setq acc (* acc v (- 1.0 v))))
		((= act +nn_act_tanh) (setq acc (* acc (- 1.0 (* v v))))))
	(elem-set dx i acc))
