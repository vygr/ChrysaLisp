(report-header "Neural networks: what the Lisp says to its natives and its shaders")
(import "lib/nn/consts.inc")
(import "lib/nn/gpu.inc")

;an activation by its number, of the native and by hand
(test-cases
	(nn-act +nn_act_none (doubles -2d 0d 3d)) (doubles -2d 0d 3d)
	(nn-act-slope +nn_act_none (doubles 0.5d) (doubles 4d)) (doubles 4d))

;and by the word a model has for it
(assert-list-eq "a number for each word of a model" (list +nn_act_none +nn_act_relu +nn_act_sigmoid +nn_act_tanh)
	(map (const nn-gpu-act) '(:none :relu :sigmoid :tanh)))

