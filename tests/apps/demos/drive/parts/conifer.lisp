(report-header "Drive: a conifer's crown, a cone in tiers")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq cf_field (pk-field "apps/demos/drive/parts/conifer.shader"))
(bind '(cf_isles cf_x cf_y cf_z) (pk-crown cf_field))
(assert-eq "its crown is the one piece" 1 cf_isles)
(assert-true "and closed, none of it at the faces of the cube it is made in" (not (pk-open? cf_field)))
(assert-true "its trunk, -0.6 up, ends in the crown"
	(< (cf_field (doubles +double_0 (const (n2d -0.6)) +double_0)) +double_0))
(defun cf-round (out up)
	; (cf-round out up) -> doubles
	;the field at places all round the trunk, so far out and up
	(apply (const doubles) (map! (lambda ()
			(defq a (/ (* +double_2pi (n2d (!))) +double_10))
			(cf_field (doubles (* out (cos a)) (n2d up) (* out (sin a))))) '() 0 10)))
(assert-true "0.3 out is in it all round near its foot"
	(every (# (< %0 +double_0)) (cf-round (const (n2d 0.3)) -0.7)))
(assert-true "and out of it all round near its top"
	(every (# (> %0 +double_0)) (cf-round (const (n2d 0.3)) 0.4)))
(assert-true "none of it under its foot, 0.75 down, nor over 0.84, its top"
	(and (>= (first cf_y) (const (n2d -0.7501))) (<= (second cf_y) (const (n2d 0.84)))))
