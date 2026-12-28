;what the Lisp and the VP of the router both go by, by their places

;a line that is looked with, or a pad's or a track's on one layer, fixeds
(enums +layer_line 0
	(enum x1 y1 x2 y2 radius gap))

;a line in the buckets of a layer: the id of the last look at it, the
;line, its two ends, the way across it, a unit, and how far across it is
(enums +record 0
	(enum id layer_line p1 p2 norm dist))

;what the native floods are given of the board, (. pcb :flood_ctx): each of
;them takes these up to the last that it wants
(enums +flood_ctx 0
	(enum nodes deform_idx deform_pts layers via_layers)
	(enum width height depth layer_width layer_height scale ids)
	(enum soft_layers hist pf)
	(enum stamp stamp_gen heap front next))
