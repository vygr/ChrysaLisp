(report-header "Members: box sections and tubes, closed, wound by their normals, panels laid in metres")

(import "lib/mesh/member.inc")
(import "lib/mesh/check.inc")

;a vertex drawn with how far along, how far round and its kind, ten
;numbers a vertex
(defq +tm_stride 10 tm_up (doubles 0d 1d 0d)
	tm_a (doubles 0d 0d 0d) tm_b (doubles 3d 4d 12d)
	tm_w 2d tm_d 1d tm_r 0.5d tm_tiny (/ 1d 1000000d))

(defun tm-attrs (along d kind)
	(doubles along d kind))

(defun tm-closed (name s)
	(defq verts (solid-verts s))
	(assert-list-eq (cat name ": closed, no edge open or doubled, every triangle turned as its normal says") '((0 0) 0)
		(list (mesh-edges verts +tm_stride) (mesh-misturned verts +tm_stride))))

(defq tm_box (solid-make) tm_tube (solid-make) tm_both (solid-make))
(member-box tm_box tm_a tm_b tm_w tm_d tm_up 1d tm-attrs)
(member-tube tm_tube tm_a tm_b tm_r 12 tm_up 2d tm-attrs)
(tm-closed "a box section" tm_box)
(tm-closed "a tube of twelve sides" tm_tube)
;four sides and two capped ends, two triangles each; twelve sides and two
;ends of ten triangles each
(assert-list-eq "a box section's triangles, a tube's triangles" '(12 44) (list
	(/ (length (solid-verts tm_box)) (* 3 +tm_stride))
	(/ (length (solid-verts tm_tube)) (* 3 +tm_stride))))
;the panels laid in metres: along runs to the member's length, 13, and
;round its section to its perimeter, 6
(defq tm_v (solid-verts tm_box) tm_most_along 0d tm_most_round 0d)
(each! (lambda ()
		(defq i (* (!) +tm_stride))
		(setq tm_most_along (max tm_most_along (elem-get tm_v (+ i 7)))
			tm_most_round (max tm_most_round (elem-get tm_v (+ i 8)))))
	'() 0 (/ (length tm_v) +tm_stride))
(assert-list-eq "along runs the member's length, round runs the section's perimeter" '(:t :t) (list
	(< (abs (- tm_most_along 13d)) tm_tiny)
	(< (abs (- tm_most_round 6d)) tm_tiny)))
;up along the member's own way is made square to it
(member-box tm_both tm_a (doubles 0d 10d 0d) tm_w tm_d tm_up 1d tm-attrs)
(tm-closed "a box whose up is its own way" tm_both)

(undef (env) '+tm_stride 'tm_up 'tm_a 'tm_b 'tm_w 'tm_d 'tm_r 'tm-attrs 'tm-closed 'tm_box 'tm_tube 'tm_both
	'tm_v 'tm_most_along 'tm_most_round 'tm_tiny)
