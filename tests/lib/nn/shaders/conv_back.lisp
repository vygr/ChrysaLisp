(report-header "Neural networks: the kernel of a convolution's error taken back, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/consts.inc")

;the error at one place out is each input under its patch by the weight it
;met there, and none elsewhere
(defq cb_small '((planes 1) (rows 3) (cols 3) (k 2) (stride 1) (pad 0) (filters 1) (oh 2) (ow 2)))
(defun cb-small (a &rest vals)
	(last (nk-run "lib/nn/shaders/conv_back.shader" (cat cb_small vals) 9
		(list (nk-floats '(0 2 0 0)) (nk-floats '(1 2 3 4)) (nk-floats a) (nk-room 9)))))
(assert-list-eq "one place's error, where its patch is" (nk-floats '(0 2 4 0 6 8 0 0 0)) (cb-small '(1 1 1 1 1 1 1 1 1)))
(assert-list-eq "a ReLU before it, none where that gave 0" (nk-floats '(0 0 4 0 6 8 0 0 0))
	(cb-small '(0 0 1 1 1 1 1 1 1) (list 'act +nn_act_relu)))
(assert-list-eq "a sigmoid" (nk-floats '(0 0.5 1 0 1.5 0 0 0 0))
	(cb-small '(1 0.5 0.5 1 0.5 1 1 1 1) (list 'act +nn_act_sigmoid)))
(assert-list-eq "a tanh" (nk-floats '(0 1.5 4 0 6 0 0 0 0))
	(cb-small '(1 0.5 0 1 0 1 1 1 1) (list 'act +nn_act_tanh)))

;it is the convolution turned: what that gives of x, with no bias, by an
;error is x by what this gives of the error. Of two samples, planes and
;filters more than one, a stride and a pad, all whole numbers so exact
(each (lambda ((rows cols k stride pad))
		(defq oh (inc (/ (- (+ rows pad pad) k) stride)) ow (inc (/ (- (+ cols pad pad) k) stride))
			vals (list '(planes 2) (list 'rows rows) (list 'cols cols) (list 'k k) (list 'stride stride) (list 'pad pad)
				'(filters 3) (list 'oh oh) (list 'ow ow) (list 'act +nn_act_none))
			ins (* 2 2 rows cols) outs (* 2 3 oh ow) x (nk-seeded 2 ins) dz (nk-seeded 4 outs) w (nk-seeded 5 (* 3 2 k k))
			given (last (nk-run "lib/nn/shaders/conv.shader" vals outs (list x w (fill (floats) 3 +float_0) (nk-room outs)))))
		(assert-list-eq (cat "the convolution turned, rows cols k stride pad " (str (list rows cols k stride pad)))
			(nk-dot given dz)
			(nk-dot x (last (nk-run "lib/nn/shaders/conv_back.shader" vals ins (list dz w x (nk-room ins)))))))
	'((5 4 3 1 0) (5 4 3 2 1) (4 6 2 2 0) (3 3 1 1 0) (6 5 3 3 2)))
