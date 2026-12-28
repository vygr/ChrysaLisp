(report-header "Neural networks: what the Lisp says to its natives and its shaders")
(import "lib/nn/consts.inc")
(import "lib/nn/gpu.inc")

;an activation by its number, of the native and by hand
(test-cases
	(nn-act +nn_act_none (doubles +double_-2 +double_0 +double_3)) (doubles +double_-2 +double_0 +double_3)
	(nn-act +nn_act_relu (doubles +double_-2 +double_0 +double_3)) (doubles +double_0 +double_0 +double_3)
	(nn-act +nn_act_sigmoid (doubles +double_0)) (doubles +double_1/2)
	(nn-act +nn_act_tanh (doubles +double_0)) (doubles +double_0)
	(nn-act-slope +nn_act_none (doubles +double_1/2) (doubles +double_4)) (doubles +double_4)
	(nn-act-slope +nn_act_relu (doubles +double_0 +double_1/2) (doubles +double_4 +double_4)) (doubles +double_0 +double_4)
	(nn-act-slope +nn_act_sigmoid (doubles +double_1/2) (doubles +double_4)) (doubles +double_1)
	(nn-act-slope +nn_act_tanh (doubles +double_1/2) (doubles +double_4)) (doubles +double_3))

;and by the word a model has for it
(assert-list-eq "a number for each word of a model" (list +nn_act_none +nn_act_relu +nn_act_sigmoid +nn_act_tanh)
	(map (const nn-gpu-act) '(:none :relu :sigmoid :tanh)))

;a, a row of 1 2 over 3 4, by b, 5 6 over 7 8, each way round by hand
(defq nc_a (doubles +double_1 +double_2 +double_3 +double_4) nc_b (doubles +double_5 +double_6 +double_7 +double_8))
(defun nc-gemm (&rest flags)
	(map (const n2i) (nn-gemm (doubles +double_1 +double_1 +double_1 +double_1) nc_a nc_b 2 2 2 (reduce (const logior) flags 0))))
(test-cases
	(nc-gemm) '(19 22 43 50)
	(nc-gemm +gemm_a_turned) '(26 30 38 44)
	(nc-gemm +gemm_b_turned) '(17 23 39 53)
	(nc-gemm +gemm_add) '(20 23 44 51))
