(import "class/hmap/struct.inc")
(import "sys/list/struct.inc")

(structure +view +hmap_size
	(offset start)
	(struct node +ln_node_size)
	(struct list +lh_list_size)
	(netid owner_id)
	(ptr dirty_region opaque_region ctx_node draws)
	(long id)
	(uint flags)
	(int ctx_x ctx_y x y w h cw ch draws_w draws_h))

(bits +view_flag 0
	(bit solid opaque dirty_all hidden at_back at_front subtree redraw nocache drawn))

;the edges a window is dragged by, its :drag_mode, 0 for none, and each
;corner, the two edges of it
(bits +drag 0
	(bit left top right bottom))
(defq +drag_left_top (+ +drag_left +drag_top) +drag_right_top (+ +drag_right +drag_top)
	+drag_left_bottom (+ +drag_left +drag_bottom) +drag_right_bottom (+ +drag_right +drag_bottom))
