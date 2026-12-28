(report-header "Neural networks: the kernel of the softmax of a batch, its error and its loss, on the CPU")
(import "./nn_kit.inc")

;the scores of four samples of three: all alike; the logs of 1 2 and 5, so
;chances of 1/8 1/4 and 5/8; ones no exp could be taken of; and one all but
;certain of another than its label
(defq lo_z (floats +float_0 +float_0 +float_0
		+float_0 (n2f (log +double_2)) (n2f (log +double_5))
		(const (n2f 1000)) (const (n2f 1000)) (const (n2f -1000))
		+float_0 (const (n2f 200)) +float_0))
(bind '(& & lo_dz lo_loss lo_guess) (nk-run "lib/nn/shaders/loss.shader" '((outs 3)) 4
	(list lo_z (nk-ints '(0 2 1 2)) (nk-room 12) (nk-room 4) (nk-ints '(-1 -1 -1 -1)))))
(defq lo_third (/ +double_1 +double_3)
	lo_want (nk-floats (list (- lo_third +double_1) lo_third lo_third 0.125 0.25 -0.375 0.5 -0.5 0 0 1 -1)))
(assert-list-eq "the error, each chance less the label's one" lo_want (nk-near lo_want lo_dz))
;the last is of the least chance a log is taken of, not of none
(defq lo_want (nk-floats (list (log +double_3) (log (const (n2d 1.6))) (log +double_2) (* (const (n2d 37)) (log +double_10)))))
(assert-list-eq "the loss, the log of the label's chance" lo_want (nk-near lo_want lo_loss))
(assert-list-eq "what each is taken for, the first of those alike" '(0 2 0 1) (nk-list lo_guess))
