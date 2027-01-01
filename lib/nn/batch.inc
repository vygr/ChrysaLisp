;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; many samples at once through a network of dense layers, ./model.inc, each
; layer one product of matrices, (nn-gemm): some five times as quick a sample
; as (nn-forward), and the gradients of them all in as few. For what has
; many things to judge at a time, the moves of a game, or learns from many.
;
;	(defq net (nn-batch-net model params) acts (nn-batch-forward net xs many))
;	(last acts)
;	(nn-batch-back net xs many acts errors) -> gradients, as the params are
;
; The samples are rows, one after the other in the one vector, and what comes
; out is turned: a row for each output, a number of it for each sample.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./model.inc")

;module
(env-push)

;a layer ready for it
(enums +nn_batch 0
	(enum ins outs act weights biases))

(defun nn-batch-net (model params)
	; (nn-batch-net model params) -> net
	(map (lambda ((kind ins outs act & w b &ignore))
			(unless (and (eql kind :dense) (nql act :softmax)) (throw "Only dense layers go many at once, and no softmax !" kind))
			(list ins outs act (slice params w (+ w (* ins outs))) (slice params b (+ b outs))))
		(nn-layers model)))

(defun nn-batch-forward (net xs many)
	; (nn-batch-forward net xs many) -> (acts ...)
	;what each layer gives of them
	(defq in xs flags +gemm_b_turned zero (first (nn-consts xs)))
	(map (lambda ((ins outs act weights biases))
			(setq in (nn-activate act (nn-gemm (fill (slice xs 0 0) (* outs many) zero) weights in outs many ins flags biases)) flags 0)
			in)
		net))

(defun nn-batch-back (net xs many acts errors)
	; (nn-batch-back net xs many acts errors) -> gradients
	;of them all together, of errors, how the loss of each grows with what came out, as that is laid, written over
	(defq l (length net) out (list) d errors zero (first (nn-consts xs)) ones (fill (slice xs 0 0) many (second (nn-consts xs))))
	(while (> l 0)
		(bind '(ins outs act weights biases) (elem-get net (-- l)))
		(nn-slope act (elem-get acts l) d)
		(defq before (if (> l 0) (elem-get acts (dec l)) xs))
		(push out (nn-gemm (fill (slice xs 0 0) outs zero) d ones outs 1 many 0)
			(nn-gemm (fill (slice xs 0 0) (* ins outs) zero) d before outs ins many (if (> l 0) +gemm_b_turned 0)))
		(if (> l 0) (setq d (nn-gemm (fill (slice xs 0 0) (* ins many) zero) weights d ins many outs +gemm_a_turned))))
	(apply (const cat) (reverse out)))

;module
(export-symbols '(nn-batch-net nn-batch-forward nn-batch-back))
(env-pop)
