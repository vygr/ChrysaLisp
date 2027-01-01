(report-header "Neural networks: the kernel of the softmax of a batch, its error and its loss, on the CPU")
(import "./nn_kit.inc")

;the scores of four samples of three: all alike; the logs of 1 2 and 5, so
;chances of 1/8 1/4 and 5/8; ones no exp could be taken of; and one all but
;certain of another than its label
(defq lo_z (floats 0f 0f 0f
		0f (n2f (log 2d)) (n2f (log 5d))
		1000f 1000f -1000f
		0f 200f 0f))
(bind '(& & lo_dz lo_loss lo_guess) (nk-run "lib/nn/shaders/loss.shader" '((outs 3)) 4
	(list lo_z (nk-ints '(0 2 1 2)) (nk-room 12) (nk-room 4) (nk-ints '(-1 -1 -1 -1)))))
(defq lo_third (/ 1d 3d)
	lo_want (nk-floats (list (- lo_third 1d) lo_third lo_third 0.125 0.25 -0.375 0.5 -0.5 0 0 1 -1)))
;the last is of the least chance a log is taken of, not of none
(defq lo_logs (nk-floats (list (log 3d) (log 1.6d) (log 2d) (* 37d (log 10d)))))
(assert-list-eq "the error, each chance less the label's one, the loss, the log of the label's chance, and what each is taken for, the first of those alike"
	(list lo_want lo_logs '(0 2 0 1)) (list (nk-near lo_want lo_dz) (nk-near lo_logs lo_loss) (nk-list lo_guess)))
