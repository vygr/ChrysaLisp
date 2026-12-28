;message structures

(structure +pcb_job 0
	(uint grid_res vias_cost)
	(uint flood_range even_range odd_range)
	(netid reply prog)
	(offset data))

;state: routing, every net routed, ended with some not routed, or with a
;fault the design rule check found
(structure +pcb_progress 0
	(uint total current state))

(enums +pcb_state 0
	(enum routing routed short drc))

;how a board is shown, as pads and tracks or as each layer's Gerber plot is, a
;button each of the mode bar
(enums +pcb_mode 0
	(enum normal gerber))

;what is shown for every layer, else the layer, 0 the first; the layer bar's
;buttons are of these from this on, so each is one after what it shows
(defq +pcb_show_all -1)
