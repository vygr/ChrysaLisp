(report-header "Neural networks: the kernel that moves a dense layer down its gradient, on the CPU")
(import "./nn_kit.inc")

;two inputs, two outputs, two samples, by hand: the gradient of the weights
;7 10 -1 -2, of the biases 3 -1, and each moved half of it, down
(defq up_w0 (nk-floats '(10 10 10 10)) up_b0 (nk-floats '(1 1)))
(bind '(& & & & up_w1 up_b1) (nk-run "lib/nn/shaders/update.shader" '((ins 2) (outs 2) (batch 2) (step 0.5)) 6
	(list up_w0 up_b0 (nk-floats '(1 -1 2 0)) (nk-floats '(1 2 3 4)) (nk-room 4) (nk-room 2))))
(assert-list-eq "each weight down its gradient, each bias down its own, those of the step left as they were" (list (nk-floats '(6.5 5 10.5 11)) (nk-floats '(-0.5 1.5)) (nk-floats '(10 10 10 10 1 1))) (list
	up_w1
	up_b1
	(cat up_w0 up_b0)))
