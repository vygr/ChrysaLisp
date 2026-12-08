;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Adam, Kingma and Ba 2015: params moved down their gradients, each by
; its own step, the mean of its gradients lately over how big they have
; lately been, so a param whose gradient is small or noisy is moved as
; far as one whose gradient is big and steady
;
; Its state is kept beside the params it moves, (adam-make), a vector as
; long as them of each mean, and how far each mean is yet from what it
; would be, the start's 0s, made up for. Of doubles or floats, its state
; the kind of its params.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")

;how much of each mean is its last, of the gradient and of its square,
;and the least the root of the second is taken as, so none divides by 0
(defq +adam_beta1 (str-to-double "0.9") +adam_beta2 (str-to-double "0.999")
	+adam_least (str-to-double "1e-8"))

(defun adam-make (params)
	; (adam-make params) -> state
	;the state of Adam for params, (means squares beta1^t beta2^t), the
	;means 0 and of the params' kind
	(defq zero (if (floats? params) +float_0 +double_0))
	(list (fill (cat params) (length params) zero) (fill (cat params) (length params) zero)
		+double_1 +double_1))

(defun adam-step (params grads state rate)
	; (adam-step params grads state rate) -> params
	;the params a step of Adam down their gradients, of their kind, in
	;place, at rate, a double, the state moved on with them
	(bind '(means squares b1 b2) state)
	(setq b1 (* b1 +adam_beta1) b2 (* b2 +adam_beta2))
	(elem-set state 2 b1)
	(elem-set state 3 b2)
	(defq kind (if (floats? params) (const n2f) (const n2d)) rest_b1 (- +double_1 +adam_beta1)
		rest_b2 (- +double_1 +adam_beta2) to_square (recip (- +double_1 b2)) least +adam_least)
	(nums-scale means (kind +adam_beta1) means)
	(nums-add-scaled means grads (kind rest_b1) means)
	(nums-scale squares (kind +adam_beta2) squares)
	(nums-add-scaled squares (defq by (nums-mul grads grads (cat grads))) (kind rest_b2) squares)
	;each param's step, its mean made up for over the root of its square's
	(each (# (elem-set by (!) (kind (+ (sqrt (* (n2d %0) to_square)) least)))) squares)
	(nums-div means by by)
	(nums-add-scaled params by (kind (neg (/ rate (- +double_1 b1)))) params))
