(report-header "Neural networks: the kernel of a dense layer's error taken back, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/consts.inc")

;two inputs, three outputs, two samples: the error at each input is the sum
;of each output's by the weight between, by hand 2 -5 and 2 -1
(defq bk_dz (nk-floats '(1 2 3 0 1 0)) bk_w (nk-floats '(1 0 2 -1 -1 -1)))
(defun bk-run (a &rest vals)
	(last (nk-run "lib/nn/shaders/back.shader" (cat (list '(ins 2) '(outs 3)) vals)
		4 (list bk_dz bk_w (nk-floats a) (nk-room 4)))))

(assert-list-eq "through the weights turned" (nk-floats '(2 -5 2 -1))
	(bk-run '(1 0 -1 5) (list 'act +nn_act_none)))
(assert-list-eq "a ReLU's, none where it gave 0" (nk-floats '(2 0 0 -1))
	(bk-run '(1 0 0 5) (list 'act +nn_act_relu)))
(assert-list-eq "a ReLU's if none is said" (nk-floats '(2 0 0 -1)) (bk-run '(1 0 0 5)))
;the slope of a sigmoid that gave a is a (1 - a), of a tanh 1 - a a
(assert-list-eq "a sigmoid's" (nk-floats '(0.5 -1.25 0 -0.1875))
	(bk-run '(0.5 0.5 1 0.25) (list 'act +nn_act_sigmoid)))
(assert-list-eq "a tanh's" (nk-floats '(1.5 -3.75 0 -1))
	(bk-run '(0.5 -0.5 -1 0) (list 'act +nn_act_tanh)))
