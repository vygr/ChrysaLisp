(report-header "A race's map: over the corner of a picture, and what a pointer on it is at")

(import "gui/lisp.inc")
(import "lib/nav/race_map.inc")

;a plan 40 metres by 90 whose corner is at 100 200 of the world, on a picture 600 by 300
(defq rm_map (Minimap) rm_back (View) rm_plan (list))
(times +race_plan_size (push rm_plan 0))
(elem-set rm_plan +race_plan_w 40)
(elem-set rm_plan +race_plan_h 90)
(elem-set rm_plan +race_plan_what :plan)
(elem-set rm_plan +race_plan_layers (list))
(assert-eq "with no place yet no view is its own" :nil (. rm_map :mine? (. rm_back :get_id)))
(. rm_map :plan rm_plan '(100 200))
(assert-true "it is made for a picture" (. rm_map :place rm_back '(600 300)))
(assert-eq "and not again for one as high" :nil (. rm_map :place rm_back '(700 300)))
(. rm_map :place rm_back '(600 300))
(defq rm_px (get :px rm_map) rm_views (. rm_back :children))
(assert-list-eq "a part of the picture's height, two canvases" (list (/ 300 +map_part) 2) (list
	rm_px
	(length rm_views)))
(assert-list-eq "each of them its own, for a button and for the wheel, and the picture is not" '(:t :nil) (list
	(if (every (# (. rm_map :mine? (. %0 :get_id))) rm_views) :t)
	(. rm_map :mine? (. rm_back :get_id))))
(assert-list-eq "its corner is in from the picture's" (list (- 600 rm_px +map_in) +map_in) (. rm_map :on_picture (. (first rm_views) :get_id) 0 0))
(assert-eq "a place of another view is no place of it" :nil (. rm_map :on_picture (. rm_back :get_id) 0 0))

;a place of the world, on the map, on the picture, and back
(assert-list-eq "a place of the world on the picture is the place it was, to a pixel or so: those that are not" '() (filter (lambda ((x z))
(bind '(mx my) (map (const n2i) (. rm_map :point x z)))
		(bind '(rx ry) (. rm_map :on_picture (. (second rm_views) :get_id) mx my))
		(bind '(wx wz) (. rm_map :world rx ry))
	(>= (max (abs (- wx (n2d x))) (abs (- wz (n2d z)))) +double_2)) '((100 200) (140 290) (112 271))))
(assert-eq "off the map is no place of it" :nil (. rm_map :world 0 0))
