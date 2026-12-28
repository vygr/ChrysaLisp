(report-header "Neural networks: the kernel of a step of Adam, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/adam.inc")

(defq ad_rate +double_1/8 ad_share +double_1/2 ad_dz (nk-floats '(1 -1 2 0)) ad_x (nk-floats '(1 2 3 4)))
(defun ad-step (t_ bufs ins outs &rest vals)
	;the step t_ of them, from 1, what each power of the betas is worked out
	(defq b1 +double_1 b2 +double_1)
	(times t_ (setq b1 (* b1 +adam_beta1) b2 (* b2 +adam_beta2)))
	(nk-run "lib/nn/shaders/adam.shader" (cat (list (list 'ins ins) (list 'outs outs) '(batch 2) (list 'share ad_share)
			(list 'rate (/ ad_rate (- +double_1 b1))) (list 'unsquash (recip (- +double_1 b2)))) vals)
		(+ (* ins outs) outs) bufs))

;the first step of any gradient but 0 is the rate, against its sign: the
;weights' are 7 10 -1 -2, the biases' 3 -1
(defq ad_w (nk-floats '(1 1 1 1)) ad_b (nk-floats '(0 0)) ad_means (fill (floats) 6 +float_0) ad_squares (cat ad_means)
	ad_bufs (list ad_dz ad_x ad_w ad_b ad_means ad_squares))
(ad-step 1 ad_bufs 2 2)
(defq ad_want (nk-floats '(0.875 0.875 1.125 1.125 -0.125 0.125)))
(assert-list-eq "the first step is the rate, down" ad_want (nk-near ad_want (cat ad_w ad_b)))

;and three steps as the Adam of Lisp has them, of the gradients' means
(defq ad_grads (nk-floats '(3.5 5 -0.5 -1 1.5 -0.5)) ad_params (nk-floats '(1 1 1 1 0 0)) ad_state (adam-make ad_params))
(times 3 (adam-step ad_params ad_grads ad_state ad_rate))
(ad-step 2 ad_bufs 2 2)
(ad-step 3 ad_bufs 2 2)
(assert-list-eq "three steps, as lib/nn/adam.inc" ad_params (nk-near ad_params (cat ad_w ad_b)))
(assert-list-eq "and the means it keeps" (first ad_state) (nk-near (first ad_state) ad_means))

;of no inputs only biases, their error a row a sample, and none past the
;least and the most it may be
(defq ad_b (nk-floats '(0 0)) ad_two (fill (floats) 2 +float_0))
(ad-step 1 (list ad_dz ad_x ad_w ad_b ad_two (cat ad_two)) 0 2 (list 'least +double_-1/16) (list 'most (const (n2d 0.03125))))
(assert-list-eq "a row of numbers, held to the least and the most" (nk-floats '(-0.0625 0.03125)) ad_b)
