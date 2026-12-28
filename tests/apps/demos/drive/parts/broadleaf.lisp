(report-header "Drive: a broadleaf's crown, wide and low to one side")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq bl_field (pk-field "apps/demos/drive/parts/broadleaf.shader"))
(bind '(bl_isles bl_x bl_y bl_z) (pk-crown bl_field))
(assert-eq "its crown is the one piece" 1 bl_isles)
(assert-true "and closed, none of it at the faces of the cube it is made in" (not (pk-open? bl_field)))
(assert-true "its trunk, -0.05 up, ends in the crown"
	(< (bl_field (doubles +double_0 +double_-1/20 +double_0)) +double_0))
(assert-true "wider than it is tall, both ways" (< (pk-long bl_y) (min (pk-long bl_x) (pk-long bl_z))))
