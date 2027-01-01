(report-header "Drive: a poplar's crown, a tall thin egg")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq pp_field (pk-field "apps/demos/drive/parts/poplar.shader"))
(bind '(pp_isles pp_x pp_y pp_z) (pk-crown pp_field))
(assert-list-eq "its crown is the one piece, and closed, none of it at the faces of the cube it is made in" '(1 :nil) (list pp_isles (pk-open? pp_field)))
(assert-true "its trunk, -0.25 up, ends in the crown"
	(< (pp_field (doubles 0d -0.25d 0d)) 0d))
(defun pp-near? (want got) (< (abs (- want got)) 0.0001d))
(assert-true "at its middle, 0.2 up, it is as deep as it is wide, 0.24"
	(pp-near? -0.24d (pp_field (doubles 0d 0.2d 0d))))
(assert-true "its top is 0.62 over that, its foot as far under, and its sides 0.24 out"
	(every (# (pp-near? 0d (pp_field %0)))
		(list (doubles 0d 0.82d 0d) (doubles 0d -0.42d 0d)
			(doubles 0.24d 0.2d 0d) (doubles 0d 0.2d -0.24d))))
(assert-true "more than twice as tall as it is wide"
	(> (pk-long pp_y) (* 2d (max (pk-long pp_x) (pk-long pp_z)))))
