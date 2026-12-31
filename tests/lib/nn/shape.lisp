(report-header "Neural networks: a network's shape changed, what it learnt kept")

(import "lib/nn/shape.inc")
(import "lib/consts/numbers.inc")

;a network of two hidden layers, its biases not 0, so its ReLUs are not
;all at their corners, and what it gives of an input
(defq ns_model (nn-model '((:input 6) (:dense 8 :relu) (:dense 8 :relu) (:dense 3 :tanh) (:loss :mse)))
	ns_params (nn-init ns_model)
	ns_x (doubles +double_1/2 +double_-1/4 (const (n2d 0.75)) +double_1/10 (const (n2d -0.6)) (const (n2d 0.3)))
	ns_close (str-to-double "1e-12"))
(each (lambda ((& & outs & & & b &ignore))
		(each! (lambda () (elem-set ns_params (+ b (!)) (* +double_1/20 (n2d (inc (!)))))) '() 0 outs))
	(nn-layers ns_model))

(defun ns-out (description params)
	; (ns-out description params) -> doubles
	(defq model (nn-model description))
	(cat (nn-forward model (nn-net model params) ns_x (nn-scratch model))))

(defun ns-of (layers)
	; (ns-of layers) -> (description params)
	(nn-dense-net 6 layers :mse))

(defun ns-same? (a b)
	; (ns-same? a b) -> :t | :nil
	(and (= (length a) (length b)) (< (nums-dot (defq d (nums-sub a b)) d) ns_close)))

(defq ns_layers (nn-dense-layers ns_model ns_params) ns_was (ns-out (nn-description ns_model) ns_params))
(assert-true "its layers back as the network they were"
	(apply ns-same? (list ns_was (apply ns-out (ns-of ns_layers)))))
(assert-list-eq "its description back" (nn-description ns_model) (first (ns-of ns_layers)))

;a layer added after a hidden one passes on what it is given, the same
(defq ns_deep (ns-of (nn-deepen ns_layers 0)))
(assert-list-eq "deepened, three hidden layers, deepened, as it was" '(3 :t) (list
	(- (length (first ns_deep)) 3)
	(if (ns-same? ns_was (apply ns-out ns_deep)) :t)))

;a layer widened, each copy and its first sharing what they pass on
(defq ns_wide (ns-of (nn-widen ns_layers 1 (list +double_1/10 +double_1/2 +double_1/2))))
(assert-list-eq "widened by three, widened, as it was" '((11 3) :t) (list
	(map! (const second) (list (first ns_wide)) 2 4)
	(if (ns-same? ns_was (apply ns-out ns_wide)) :t)))

;more inputs, whatever they are, till it learns of them
(bind '(ns_descr ns_more) (nn-dense-net 8 (nn-more-ins ns_layers 2) :mse))
(defq ns_model_more (nn-model ns_descr))
(assert-true "of more inputs, as it was" (ns-same? ns_was (cat (nn-forward ns_model_more (nn-net ns_model_more ns_more) (cat ns_x (doubles +double_3 +double_-1)) (nn-scratch ns_model_more)))))

;narrowed and taken out, of the shape asked, and still a network
(defq ns_thin (ns-of (nn-narrow ns_layers 0 2)) ns_flat (ns-of (nn-shallow ns_layers 0)))
(assert-list-eq "narrowed by two, narrowed, three outputs" '(6 3) (list
	(second (second (first ns_thin)))
	(length (apply ns-out ns_thin))))
(assert-list-eq "shallowed, one hidden layer, shallowed, params as many as the shape has" (list 1 (nn-params (nn-model (first ns_flat)))) (list
	(- (length (first ns_flat)) 3)
	(length (second ns_flat))))

;a step of a seed, within its limits, every time
(defq ns_limits '(1 4 8 8 96))
(assert-list-eq "a step within the limits, those seeds that are not" '() (filter (lambda (seed)
		(bind '(description params) (nn-reshape ns_model ns_params seed ns_limits))
		(defq hidden (map! (const second) (list description) 1 -3))
		(nand (<= 1 (length hidden) 4) (every (# (<= 8 %0 96)) hidden)
			(= (nn-params (nn-model description)) (length params))))
	(map! (# (+ 1000 (!))) '() 0 16)))
;at its least, only deepened or widened
(defq ns_least (nn-model '((:input 6) (:dense 8 :relu) (:dense 3 :tanh) (:loss :mse))))
(assert-list-eq "at its least, more, those seeds that are not" '() (filter (lambda (seed)
		(bind '(description &ignore) (nn-reshape ns_least (nn-init ns_least) seed ns_limits))
		(defq hidden (map! (const second) (list description) 1 -3))
		(nor (> (length hidden) 1) (> (first hidden) 8)))
	(map! (# (+ 2000 (!))) '() 0 8)))
;the least and the most the shape it has, none of the four can be
(bind '(ns_same &ignore) (nn-reshape ns_least (nn-init ns_least) 2000 '(1 1 8 8 8)))
(assert-list-eq "with nothing that can be, as it was" '(8) (map! (const second) (list ns_same) 1 -3))
