(report-header "Flight: the craft's parts, the forms that make them, and what the scout and the triangle are made of")
(import "apps/demos/flight/craft.inc")
(import "lib/mesh/check.inc")
(import "././untrue_kit.inc")

;the farm is given a part by its place in the list, and a craft asks for it
;by its name
(assert-list-eq "each at the place its name says"
	'("{saucer}" "{ring}" "{lattice}" "{ball}" "{blob}" "{delta}" "{bell}" "{top}" "{cow}")
	(map (# (second (split (first (elem-get craft_parts %0)) " ")))
		(list +craft_saucer +craft_ring +craft_lattice +craft_ball +craft_blob +craft_delta +craft_bell +craft_top +craft_cow)))
(assert-list-eq "the shard alone lit flat, the rest smooth" (list +craft_shard)
	(filter (const identity) (map (# (if (second %0) (!))) craft_parts)))

;what makes a part, a change to any of which makes it again
(defq cr_child "apps/demos/flight/child.lisp" cr_mine "apps/demos/flight/craft.inc" cr_field "apps/demos/flight/parts/cow.shader"
	cr_of_cow (part-sources cr_child "(part-corners {cow} 24)") cr_of_shard (part-sources cr_child "(mesh-corners (Mesh-shard))"))
(assert-true "a part of a field is of the child, what it imports and its field, files there are, and one not of a field of all but that"
	(and (every (# (find %0 cr_of_cow)) (list cr_child cr_mine cr_field)) (every (# (> (age %0) 0)) cr_of_cow) (= (dec (length cr_of_cow)) (length cr_of_shard))))

;the shard, the one part not of a field: four corners each as far from each
;other, closed, each face out
(defq cr_shard (nums-convert (mesh-corners (Mesh-shard)) (doubles)) +cr_corner 7
	cr_ends (map (# (slice %0 0 3)) (partition cr_shard +cr_corner)))
(assert-list-eq "a shard is four triangles, no edge of it open nor there twice, each round the way its normal says" '(12 0 0 0) (cat (list (length cr_ends)) (mesh-edges cr_shard +cr_corner) (list (mesh-misturned cr_shard +cr_corner))))
(assert-true "and its normal is away from the middle"
	(every (# (> (nums-dot (slice %0 0 3) (slice %0 4 7)) +double_0)) (partition cr_shard +cr_corner)))
(assert-true "every edge as long as any other"
	(every (lambda ((a b c))
			(every (# (< (abs (- (vec-dist %0 %1) (vec-dist (first cr_ends) (second cr_ends)))) (const (n2d 0.0001))))
				(list a b c) (list b c a)))
		(partition cr_ends 3)))

;the scout and the triangle, craft of more than one demo
(defun cr-parts (craft) (map (# (get :part %0)) (. craft :children)))
(defun cr-lamps (craft)
	; (cr-lamps craft) -> (matrix ...)
	(map (# (. %0 :get_matrix)) (filter (# (= (get :part %0) +craft_ball)) (. craft :children))))
(defun cr-middle (mats)
	; (cr-middle mats) -> (x z)
	;the middle of where the matrices put things
	(map (lambda (i) (/ (reduce (# (+ %0 (elem-get %1 i))) mats +double_0) (n2d (length mats)))) '(3 11)))
(defq cr_node (Scene-node) cr_scout (craft-scout cr_node) cr_tri (craft-triangle (Scene-node)))
(bind '(cr_nose cr_left cr_right) (map (# (map (const n2q) (list (elem-get %0 3) (elem-get %0 11)))) (cr-lamps cr_tri)))
(assert-list-eq "the scout a saucer, a ring and four lamps, the triangle a delta, a ring and three" (list (list +craft_saucer +craft_ring +craft_ball +craft_ball +craft_ball +craft_ball) (list +craft_delta +craft_ring +craft_ball +craft_ball +craft_ball))
	(map cr-parts (list cr_scout cr_tri)))
(assert-list-eq "what is not so of them" '() (untrue
	"the scout's parts on the node it is given" (eql cr_node cr_scout)
	"its lamps under it, round its middle" (and (every (# (< (elem-get %0 7) +double_0)) (cr-lamps cr_scout)) (every (# (< (abs %0) (const (n2d 0.0001)))) (cr-middle (cr-lamps cr_scout))))
	"a lamp of the triangle ahead at its nose, on its middle" (and (= (first cr_nose) 0.0) (> (second cr_nose) 0.0))
	"one at each wing behind, as far out as the other" (and (< (abs (+ (first cr_left) (first cr_right))) 0.001) (> (first cr_left) 0.0)
		(= (second cr_left) (second cr_right)) (< (second cr_left) 0.0))))

;a part with nothing said of its panels and its lamps has none
(defq cr_part (part-node +craft_ball (rgb 1.0 0.5 0) (rgb 0 0 0) +double_1))
(assert-list-eq "no panels, no lamps, and a colour is doubles of what it is written in" (list +double_0 (rgb 0 0 0) (list +double_1 +double_1/2 +double_0)) (list (get :panels cr_part) (get :lamps cr_part) (map (const identity) (get :tint cr_part))))
