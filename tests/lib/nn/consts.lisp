(report-header "Neural networks: what the Lisp says to its natives and its shaders")
(import "lib/nn/consts.inc")
(import "lib/nn/gpu.inc")

;an activation by its number, of the native and by hand
(test-cases
	(nn-act +nn_act_none (doubles +double_-2 +double_0 +double_3)) (doubles +double_-2 +double_0 +double_3)
	(nn-act-slope +nn_act_none (doubles +double_1/2) (doubles +double_4)) (doubles +double_4))

;and by the word a model has for it
(assert-list-eq "a number for each word of a model" (list +nn_act_none +nn_act_relu +nn_act_sigmoid +nn_act_tanh)
	(map (const nn-gpu-act) '(:none :relu :sigmoid :tanh)))

