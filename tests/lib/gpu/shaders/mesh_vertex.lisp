(report-header "Shader mesh_vertex: a vertex by its object's matrix and then the view's")

(import "./shade_kit.inc")

(defq hv_native (sk-vertex "mesh_vertex")
	hv_at (first (sk-place hv_native '((1.0 2.0 3.0 1.0  1.0 0.0 0.0)) (list (list 'model +sk_model) (list 'lens +sk_lens)))))
;a quarter turn has 1 2 3 at -2 1 3, moved by 5 6 7, and the view last
(assert-list-eq "it is placed by the two, its normal is turned, and not moved, less light by how deep it is in the view, one over it and 2" '(:t :t :t) (list
	(if (sk-near? '(3.0 7.0 10.0 2.0) (slice hv_at 0 4)) :t)
	(if (sk-near? '(0.0 1.0 0.0) (slice hv_at 4 7)) :t)
	(if (sk-near? 0.1429 (last hv_at)) :t)))
