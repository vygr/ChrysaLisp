(report-header "Drive: a birch's crown, tall, thin and light")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq pi_field (pk-field "apps/demos/drive/parts/birch.shader"))
(bind '(pi_isles pi_x pi_y pi_z) (pk-crown pi_field))
(assert-eq "its crown is the one piece" 1 pi_isles)
(assert-true "and closed, none of it at the faces of the cube it is made in" (not (pk-open? pi_field)))
(assert-true "its trunk, 0.1 up, ends in the crown"
	(< (pi_field (doubles +double_0 +double_1/10 +double_0)) +double_0))
(assert-true "taller than it is wide, by a third or more"
	(> (* (pk-long pi_y) (const (n2d 0.75))) (max (pk-long pi_x) (pk-long pi_z))))
