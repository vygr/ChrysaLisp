;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the error of a layer of average pooling taken back to its inputs, each
; the error of its block's average over q^2, 0 where no block is, then
; the slope of the activation of the layer before, whose outputs a are
; those inputs. An index for each input of each sample
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/consts.inc")

(defbuffer dz :float :read)
(defbuffer a :float :read)
(defbuffer dx :float :write)
(definput :int planes 6)
(definput :int rows 28)
(definput :int cols 28)
(definput :int q 2)
(definput :int oh 14)
(definput :int ow 14)
;the activation of the layer before, a +nn_act, tanh if not given
(definput :int act 3)

(defun main :void (:int i)
	(defq per (* rows cols) sc (/ i per) p (- i (* sc per)) iy (/ p cols) ix (- p (* iy cols))
		oy (/ iy q) ox (/ ix q) acc 0.0 v (elem-get a i))
	(when (and (< oy oh) (< ox ow))
		(setq acc (* (elem-get dz (+ (* (+ (* sc oh) oy) ow) ox)) (/ 1.0 (float (* q q))))))
	(cond
		((= act +nn_act_relu) (when (<= v 0.0) (setq acc 0.0)))
		((= act +nn_act_sigmoid) (setq acc (* acc v (- 1.0 v))))
		((= act +nn_act_tanh) (setq acc (* acc (- 1.0 (* v v))))))
	(elem-set dx i acc))
