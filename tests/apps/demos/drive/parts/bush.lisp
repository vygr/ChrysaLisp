(report-header "Drive: a bush, balls run together")
;makes the native code of the crown's field the first time a CPU meets it

(import "././parts_kit.inc")

(defq bu_field (pk-field "apps/demos/drive/parts/bush.shader"))
(bind '(bu_isles bu_x bu_y bu_z) (pk-crown bu_field))
(assert-eq "its crown is the one piece" 1 bu_isles)
(assert-true "and closed, none of it at the faces of the cube it is made in" (not (pk-open? bu_field)))
(assert-true "it has no trunk, so it reaches under the middle, to the land" (< (first bu_y) +double_0))
(defq bu_longs (map (const pk-long) (list bu_x bu_y bu_z)))
(assert-true "round, no way of it half as long again as another"
	(< (reduce (const max) bu_longs) (* (reduce (const min) bu_longs) (const (n2d 1.5)))))
