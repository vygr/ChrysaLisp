(report-header "Neural networks: the kernel that moves a layer of convolutions down its gradient, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/consts.inc")

;by hand: an error at one place out has for a gradient the patch it met,
;2 3 5 6 of 1 to 9, twice it, and its bias's is the error; each moved half
(bind '(& & & & cu_w1 cu_b1) (nk-run "lib/nn/shaders/conv_update.shader"
	'((planes 1) (rows 3) (cols 3) (k 2) (stride 1) (pad 0) (filters 1) (oh 2) (ow 2) (batch 1) (step 0.5)) 5
	(list (nk-floats '(10 10 10 10)) (nk-floats '(1)) (nk-floats '(0 2 0 0)) (nk-floats '(1 2 3 4 5 6 7 8 9)) (nk-room 4) (nk-room 1))))
(assert-list-eq "each weight down its gradient" (nk-floats '(8 7 5 4)) cu_w1)
(assert-list-eq "the bias down its own" (nk-floats '(0)) cu_b1)

;what a convolution gives is of the first degree in its weights and biases,
;so what it gives by an error is each weight and bias by its gradient, summed
(each (lambda ((rows cols k stride pad))
		(defq oh (inc (/ (- (+ rows pad pad) k) stride)) ow (inc (/ (- (+ cols pad pad) k) stride))
			vals (list '(planes 2) (list 'rows rows) (list 'cols cols) (list 'k k) (list 'stride stride) (list 'pad pad)
				'(filters 3) (list 'oh oh) (list 'ow ow) (list 'act +nn_act_none) '(batch 2) '(step 1))
			outs (* 2 3 oh ow) nw (* 3 2 k k) x (nk-seeded 2 (* 2 2 rows cols)) dz (nk-seeded 4 outs) w (nk-seeded 5 nw) b (nk-seeded 7 3)
			given (last (nk-run "lib/nn/shaders/conv.shader" vals outs (list x w b (nk-room outs)))))
		(bind '(& & & & w1 b1) (nk-run "lib/nn/shaders/conv_update.shader" vals (+ nw 3) (list w b dz x (nk-room nw) (nk-room 3))))
		(defq params (cat w b))
		(assert-list-eq (cat "each by its gradient, rows cols k stride pad " (str (list rows cols k stride pad)))
			(nk-dot given dz) (nk-dot params (nums-sub params (cat w1 b1)))))
	'((5 4 3 1 0) (5 4 3 2 1) (4 6 2 2 0) (3 3 1 1 0) (6 5 3 3 2)))
