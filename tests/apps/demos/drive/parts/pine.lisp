(report-header "Drive: a pine's crown, flat clumps high up")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq pn_field (pk-field "apps/demos/drive/parts/pine.shader"))
(bind '(pn_isles pn_x pn_y pn_z) (pk-crown pn_field))
(assert-eq "its crown is the one piece" 1 pn_isles)
(assert-true "and closed, none of it at the faces of the cube it is made in" (not (pk-open? pn_field)))
(assert-true "its trunk, 0.45 up, ends in the crown"
	(< (pn_field (doubles +double_0 (const (n2d 0.45)) +double_0)) +double_0))
(assert-true "all of it over the middle, the trunk bare under it" (> (first pn_y) +double_0))
(assert-true "wider than it is tall, both ways" (< (pk-long pn_y) (min (pk-long pn_x) (pk-long pn_z))))
