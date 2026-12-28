;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the Lisp of a network says to its natives and its shaders,
; imported by ./model.inc and by ./shaders, included by ./lisp.vp
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;an activation, as (nn-act), (nn-act-slope) and the kernels are given it
(enums +nn_act 0
	(enum none relu sigmoid tanh))
;the flags of (nn-gemm): a is given turned, b is, the product is added to c
(bits +gemm 0
	(bit a_turned b_turned add))
