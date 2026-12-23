(report-header "Members: box sections and tubes, closed, wound by their normals, panels laid in metres")

(import "lib/mesh/member.inc")
(import "lib/mesh/check.inc")
(import "lib/consts/numbers.inc")

;a vertex drawn with how far along, how far round and its kind, ten
;numbers a vertex
(defq +tm_stride 10 tm_up (doubles +double_0 +double_1 +double_0)
	tm_a (doubles +double_0 +double_0 +double_0) tm_b (doubles +double_3 +double_4 (const (n2d 12)))
	tm_w +double_2 tm_d +double_1 tm_r +double_1/2 tm_tiny (/ +double_1 (const (n2d 1000000))))

(defun tm-attrs (along d kind)
	(doubles along d kind))

(defun tm-closed (name s)
	(defq verts (solid-verts s))
	(assert-list-eq (cat name ": closed, no edge open or doubled") '(0 0) (mesh-edges verts +tm_stride))
	(assert-eq (cat name ": every triangle turned as its normal says") 0 (mesh-misturned verts +tm_stride)))

(defq tm_box (solid-make) tm_tube (solid-make) tm_both (solid-make))
(member-box tm_box tm_a tm_b tm_w tm_d tm_up +double_1 tm-attrs)
(member-tube tm_tube tm_a tm_b tm_r 12 tm_up +double_2 tm-attrs)
(tm-closed "a box section" tm_box)
(tm-closed "a tube of twelve sides" tm_tube)
;four sides and two capped ends, two triangles each; twelve sides and two
;ends of ten triangles each
(assert-eq "a box section's triangles" 12 (/ (length (solid-verts tm_box)) (* 3 +tm_stride)))
(assert-eq "a tube's triangles" 44 (/ (length (solid-verts tm_tube)) (* 3 +tm_stride)))
;the panels laid in metres: along runs to the member's length, 13, and
;round its section to its perimeter, 6
(defq tm_v (solid-verts tm_box) tm_most_along +double_0 tm_most_round +double_0)
(each! (lambda ()
		(defq i (* (!) +tm_stride))
		(setq tm_most_along (max tm_most_along (elem-get tm_v (+ i 7)))
			tm_most_round (max tm_most_round (elem-get tm_v (+ i 8)))))
	'() 0 (/ (length tm_v) +tm_stride))
(assert-true "along runs the member's length" (< (abs (- tm_most_along (const (n2d 13)))) tm_tiny))
(assert-true "round runs the section's perimeter" (< (abs (- tm_most_round +double_6)) tm_tiny))
;up along the member's own way is made square to it
(member-box tm_both tm_a (doubles +double_0 +double_10 +double_0) tm_w tm_d tm_up +double_1 tm-attrs)
(tm-closed "a box whose up is its own way" tm_both)

(undef (env) '+tm_stride 'tm_up 'tm_a 'tm_b 'tm_w 'tm_d 'tm_r 'tm-attrs 'tm-closed 'tm_box 'tm_tube 'tm_both
	'tm_v 'tm_most_along 'tm_most_round 'tm_tiny)
