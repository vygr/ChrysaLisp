(report-header "Pcb: the places the router's Lisp and its VP both go by are where the Lisp puts them")
(import "apps/science/pcb/struct.inc")
(defq *app_root* "apps/science/pcb/")
(import "apps/science/pcb/router.inc")

(defq ps_line (Layer-line 1.0 2.0 4.0 6.0 0.5 0.25))
(assert-list-eq "a line's fields by their names" '(1.0 2.0 4.0 6.0 0.5 0.25)
	(map (# (elem-get ps_line %0)) (list +layer_line_x1 +layer_line_y1 +layer_line_x2 +layer_line_y2 +layer_line_radius +layer_line_gap)))
(assert-eq "and no more of them" +layer_line_size (length ps_line))

;3 along, 4 up, 5 long: the way across is (-4 3) / 5 or the other way
(defq ps_record (Record 9 ps_line))
(assert-list-eq "a record's id, line and ends" (list 9 ps_line (fixeds 1.0 2.0) (fixeds 4.0 6.0))
	(map (# (elem-get ps_record %0)) (list +record_id +record_layer_line +record_p1 +record_p2)))
(bind '(ps_nx ps_ny) (elem-get ps_record +record_norm))
(defun ps-near (a b) (< (abs (- a b)) 0.001))
(assert-true "the way across is square to the line, and one long"
	(and (ps-near 0.0 (+ (* 3.0 ps_nx) (* 4.0 ps_ny))) (ps-near 1.0 (+ (* ps_nx ps_nx) (* ps_ny ps_ny)))))
(assert-true "both its ends are as far across" (and (ps-near (elem-get ps_record +record_dist) (+ ps_nx (* 2.0 ps_ny)))
	(ps-near (elem-get ps_record +record_dist) (+ (* 4.0 ps_nx) (* 6.0 ps_ny)))))
(assert-eq "and no more of them" +record_size (length ps_record))

;the floods are given what they take, each in its place
(defq ps_ctx (. (Pcb 6 5 2 2 0 0 1 1 1) :flood_ctx))
(assert-eq "all of it" +flood_ctx_size (length ps_ctx))
(assert-list-eq "a board of 6 by 5 by 2 at two nodes to each, its lines in a bucket for each" '(12 10 2 6 5 0.5)
	(map (# (elem-get ps_ctx %0)) (list +flood_ctx_width +flood_ctx_height +flood_ctx_depth
		+flood_ctx_layer_width +flood_ctx_layer_height +flood_ctx_scale)))
(assert-list-eq "what is kept of each node is as many as there are" '(240 240 240 240)
	(map (# (length (elem-get ps_ctx %0))) (list +flood_ctx_nodes +flood_ctx_deform_idx +flood_ctx_hist +flood_ctx_stamp)))
(assert-list-eq "of the buckets a list each layer, a list each" '((30 30) (30 30) (30 30))
	(map (# (map (const length) (elem-get ps_ctx %0))) (list +flood_ctx_layers +flood_ctx_via_layers +flood_ctx_soft_layers)))
(assert-list-eq "nothing on a front or waiting" '(0 0 0)
	(map (# (length (elem-get ps_ctx %0))) (list +flood_ctx_heap +flood_ctx_front +flood_ctx_next)))
