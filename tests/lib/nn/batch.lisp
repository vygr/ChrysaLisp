(report-header "Many samples at once through a network, lib/nn/batch.inc")

(import "lib/nn/batch.inc")

;the same as one at a time, lib/nn/model.inc, for more samples than a layer has units and for fewer
(defq nb_model (nn-model '((:input 7) (:dense 5 :sigmoid) (:dense 4 :relu) (:dense 3 :tanh) (:loss :mse)) :floats)
	nb_params (nn-init nb_model) nb_net (nn-net nb_model nb_params) nb_scratch (nn-scratch nb_model) nb_batch (nn-batch-net nb_model nb_params))

(defun nb-some (many)
	; (nb-some num) -> floats
	(defq out (cap many (floats)))
	(times many (push out (n2f (- (random 2d) 1d))))
	out)

(defun nb-off (many)
	; (nb-off many) -> (off off)
	;how far what comes out is from that of each by itself, and the gradients of them all from the sum of theirs
	(defq xs (nb-some (* many 7)) ts (nb-some (* many 3)) grads (nn-zeros nb_model) acts (nn-batch-forward nb_batch xs many) out (last acts) errors (cat out) off 0f)
	(times many
		(defq i (!) x (slice xs (* i 7) (* (inc i) 7)) target (slice ts (* i 3) (* (inc i) 3)) one (nn-forward nb_model nb_net x nb_scratch))
		(each (# (defq at (+ i (* (!) many)))
				(setq off (max off (abs (- %0 (elem-get out at)))))
				(elem-set errors at (- (elem-get out at) %1))) one target)
		(nn-backward nb_model nb_net grads x nb_scratch target))
	(list off (reduce (const max) (nums-abs (nums-sub (nn-batch-back nb_batch xs many acts errors) (nn-flat grads))))))

(assert-list-eq "what comes out, and the gradients, are those of each by itself" '()
	(filter (lambda ((many off)) (some (# (> %0 0.00001f)) off)) (map (# (list %0 (nb-off %0))) '(1 2 4 9))))
(assert-error "only dense layers" (nn-batch-net (nn-model '((:input 1 4 4) (:conv 2 3 :relu) (:dense 3 :softmax)) :floats) (floats)) "Only dense layers")
