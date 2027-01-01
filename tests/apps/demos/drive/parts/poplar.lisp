(report-header "Drive: a poplar's crown, a tall thin egg")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq pp_field (pk-field "apps/demos/drive/parts/poplar.shader"))
(bind '(pp_isles pp_x pp_y pp_z) (pk-crown pp_field))
(assert-list-eq "its crown is the one piece, and closed, none of it at the faces of the cube it is made in" '(1 :nil) (list pp_isles (pk-open? pp_field)))
(assert-true "its trunk, -0.25 up, ends in the crown"
	(< (pp_field (doubles +double_0 +double_-1/4 +double_0)) +double_0))
(defun pp-near? (want got) (< (abs (- want got)) 0.0001d))
(assert-true "at its middle, 0.2 up, it is as deep as it is wide, 0.24"
	(pp-near? -0.24d (pp_field (doubles +double_0 +double_1/5 +double_0))))
(assert-true "its top is 0.62 over that, its foot as far under, and its sides 0.24 out"
	(every (# (pp-near? +double_0 (pp_field %0)))
		(list (doubles +double_0 0.82d +double_0) (doubles +double_0 -0.42d +double_0)
			(doubles 0.24d +double_1/5 +double_0) (doubles +double_0 +double_1/5 -0.24d))))
(assert-true "more than twice as tall as it is wide"
	(> (pk-long pp_y) (* +double_2 (max (pk-long pp_x) (pk-long pp_z)))))
