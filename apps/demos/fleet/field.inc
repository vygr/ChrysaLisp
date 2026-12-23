;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the field the battle is in: what is within +field_far of what yet
; stands, the station, a drum, each ship, a box, and the way from the one
; to the other, a line. The fighter is kept in it, and what drifts out of
; it goes to dust, ./adrift.inc, so nothing is ever looked for in the dark.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")

;how far from what stands the field goes, metres
(defq +field_far (n2d 600))

;module
(env-push)

(defun near-box (p lo hi)
	; (near-box p lo hi) -> at
	;what of a box is nearest a place, that place if it is in it
	(nums-max lo (nums-min hi p)))

(defun near-line (p a b)
	; (near-line p a b) -> at
	;what of a line from a to b is nearest a place
	(defq way (nums-sub b a) long (max (nums-dot way way) +double_1))
	(nums-add a (nums-scale way (max +double_0 (min +double_1 (/ (nums-dot (nums-sub p a) way) long))))))

(defun near-drum (p r lo hi)
	; (near-drum p r lo hi) -> at
	;what of a drum about z, so wide each way, from lo to hi along it, is
	;nearest a place
	(bind '(x y z) p)
	(defq off (sqrt (+ (* x x) (* y y))) in (if (> off r) (/ r off) +double_1))
	(doubles (* x in) (* y in) (max lo (min hi z))))

(defun field-nearest (p ats)
	; (field-nearest p (at ...)) -> (far out)
	;how far a place is from the nearest of some, and the way out from that,
	;any way if it is there
	(defq far :nil by :nil)
	;none left at all, from the middle
	(if (empty? ats) (setq ats (const `'(,(doubles +double_0 +double_0 +double_0)))))
	(each (lambda (at)
			(defq off (nums-sub p at) d (vec-length off))
			(if (or (not far) (< d far)) (setq far d by off)))
		ats)
	(list far (if (> far (const (n2d 0.001))) (nums-scale by (/ +double_1 far)) (const (doubles +double_0 +double_0 +double_1)))))

;module
(export-symbols '(near-box near-line near-drum field-nearest))
(env-pop)
