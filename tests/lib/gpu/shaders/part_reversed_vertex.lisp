(report-header "Shader part_reversed_vertex: a part, in a frame whose depth is reversed")

(import "./shade_kit.inc")

(defq rp_native (sk-vertex "part_reversed_vertex")
	rp_at (first (sk-place rp_native '((1.0 2.0 3.0 1.0  1.0 0.0 0.0)) (list (list 'model +sk_model) (list 'lens +sk_lens)))))
(assert-true "where it is on the view, in the world, its normal and where on the part, as part_vertex has them"
	(sk-near? '(3.0 7.0 10.0 2.0  3.0 7.0 10.0  0.0 1.0 0.0  1.0 2.0 3.0) rp_at))
(assert-true "it says its depth is reversed, and part_vertex does not"
	(and (shader-reversed (first rp_native)) (not (shader-reversed (shader-load (sk-file "part_vertex"))))))
(assert-true "it is part_vertex, form for form, but for that" (sk-same? "part_vertex" "part_reversed_vertex"))
