;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; One double: an angle brought into a turn, a number slow at both ends,
; and one that follows another by a spring.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")

(defun angle-near (a)
	; (angle-near a) -> double
	;an angle as the same one from -pi to pi, half a turn either way at most
	(- a (* +double_2pi (floor (+ (/ a +double_2pi) +double_1/2)))))

(defun angle-round (a)
	; (angle-round a) -> double
	;an angle as the same one from 0 up to 2 pi. One less than 0 by less than
	;a double can tell from a whole turn is 0
	(defq a (- a (* +double_2pi (floor (/ a +double_2pi)))))
	(if (< a +double_2pi) a +double_0))

(defun ease-unit (k)
	; (ease-unit k) -> double
	;0 to 1 as k is, slow at both ends, 0 below and 1 above: the shaders'
	;(ease) of 0 to 1, lib/gpu/shaders/noise.shader
	(defq k (max +double_0 (min +double_1 k)))
	(* k k (- +double_3 (* +double_2 k))))

(defun spring-step (x v to dt k &optional zeta)
	; (spring-step x v to dt k [zeta]) -> (x v)
	;x moved toward to by a spring of stiffness k, damped by zeta: 1, if not
	;given, just enough never to go past it, more slower to it, less swinging
	;past; v how fast it moves. A step of no more than a tenth of a second
	(setd zeta +double_1)
	(defq dt (min dt +double_1/10) v (+ v (* (- (* k k (- to x)) (* +double_2 zeta k v)) dt)))
	(list (+ x (* v dt)) v))
