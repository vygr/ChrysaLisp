(report-header "Neural networks: the kernel of a dense layer forward, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/consts.inc")

;two inputs, three outputs, two samples, the batch one number into x; what
;it adds up to worked out by hand
(defq fw_x (nk-floats '(99 1 2 -3 4)) fw_w (nk-floats '(1 0 2 -1 -1 -1)) fw_b (nk-floats '(0.5 0 1))
	fw_sums (nk-doubles '(1.5 0 -2 -2.5 -10 0)))
(defun fw-run (&rest vals)
	(last (nk-run "lib/nn/shaders/forward.shader" (cat (list '(ins 2) '(outs 3) '(x_from 1)) vals)
		(length fw_sums) (list fw_x fw_w fw_b (nk-room (length fw_sums))))))
(defun fw-of (f)
	;an activation of each of the sums, as it is written
	(map f fw_sums))

(assert-list-eq "no activation, b + W x of each sample" (nk-floats fw_sums)
	(nk-near fw_sums (fw-run (list 'act +nn_act_none))))
(assert-list-eq "a ReLU, none under 0" (nk-floats '(1.5 0 0 0 0 0)) (fw-run (list 'act +nn_act_relu)))
(assert-list-eq "a ReLU if none is said" (nk-floats '(1.5 0 0 0 0 0)) (fw-run))
(defq fw_want (nk-floats (fw-of (# (recip (+ +double_1 (exp (neg %0))))))))
(assert-list-eq "a sigmoid" fw_want (nk-near fw_want (fw-run (list 'act +nn_act_sigmoid))))
(defq fw_want (nk-floats (fw-of (const tanh))))
(assert-list-eq "a tanh" fw_want (nk-near fw_want (fw-run (list 'act +nn_act_tanh))))
