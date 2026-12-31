(report-header "Neural networks: the kernel of a layer of convolutions, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/model.inc")

;a filter of 1 0 0 1 and a bias of a half over 1 to 9, by hand: the corners
;of each 2 by 2 patch
(defq cv_x (nk-floats '(1 2 3 4 5 6 7 8 9)) cv_w (nk-floats '(1 0 0 1)) cv_b (nk-floats '(0.5)))
(defun cv-run (n &rest vals)
	(last (nk-run "lib/nn/shaders/conv.shader" (cat '((planes 1) (rows 3) (cols 3) (k 2) (filters 1) (oh 2) (ow 2)) vals)
		n (list cv_x cv_w cv_b (nk-room n)))))
(assert-list-eq "each patch by the filter, and its bias" (nk-floats '(6.5 8.5 12.5 14.5))
	(cv-run 4 '(stride 1) '(pad 0) (list 'act +nn_act_none)))
(assert-list-eq "from a pad before the edges, two apart, outside them 0" (nk-floats '(1.5 3.5 7.5 14.5))
	(cv-run 4 '(stride 2) '(pad 1) (list 'act +nn_act_none)))

;two planes, three filters, two samples, a stride and a pad, of each
;activation, as the net of the CPU gives them
(assert-list-eq "as the CPU's net, those activations that are not" '() (filter (lambda ((act code))
		(defq model (nn-model (list '(:input 2 5 4) (list :conv 3 3 act :stride 2 :pad 1) '(:loss :mse)) :floats)
			params (nums-scale (nk-seeded 5 (nn-params model)) +float_1/8) layer (first (nn-layers model))
			net (nn-net model params) work (nn-scratch model) x (nk-seeded 2 (* 2 (nn-ins model)))
			want (cat (nn-forward model net (slice x 0 (nn-ins model)) work)))
		(bind '(planes rows cols k stride pad filters oh ow) (elem-get layer +nn_layer_shape))
		(setq want (cat want (nn-forward model net (slice x (nn-ins model) -1) work)))
		(nql (str want)
			(str (nk-near want (last (nk-run "lib/nn/shaders/conv.shader"
				(list (list 'planes planes) (list 'rows rows) (list 'cols cols) (list 'k k) (list 'stride stride) (list 'pad pad)
					(list 'filters filters) (list 'oh oh) (list 'ow ow) (list 'act code))
				(length want) (list x (slice params 0 (elem-get layer +nn_layer_biases))
					(slice params (elem-get layer +nn_layer_biases) -1) (nk-room (length want)))))))))
	(list (list :none +nn_act_none) (list :relu +nn_act_relu) (list :sigmoid +nn_act_sigmoid) (list :tanh +nn_act_tanh))))
