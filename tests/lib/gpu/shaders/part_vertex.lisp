(report-header "Shader part_vertex: a part placed by its matrix and then the view's")

(import "./shade_kit.inc")

(defq vp_native (sk-vertex "part_vertex")
	vp_at (first (sk-place vp_native '((1.0 2.0 3.0 1.0  1.0 0.0 0.0)) (list (list 'model +sk_model) (list 'lens +sk_lens)))))
(assert-list-eq "where it is on the view, where it is in the world, not the view's, its normal turned, and not moved, and where it is on the part" '(:t :t :t :t) (list
	(if (sk-near? '(3.0 7.0 10.0 2.0) (slice vp_at 0 4)) :t)
	(if (sk-near? '(3.0 7.0 10.0) (slice vp_at 4 7)) :t)
	(if (sk-near? '(0.0 1.0 0.0) (slice vp_at 7 10)) :t)
	(if (sk-near? '(1.0 2.0 3.0) (slice vp_at 10 13)) :t)))
