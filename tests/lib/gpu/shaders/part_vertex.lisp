(report-header "Shader part_vertex: a part placed by its matrix and then the view's")

(import "./shade_kit.inc")

(defq vp_native (sk-vertex "part_vertex")
	vp_at (first (sk-place vp_native '((1.0 2.0 3.0 1.0  1.0 0.0 0.0)) (list (list 'model +sk_model) (list 'lens +sk_lens)))))
(assert-true "where it is on the view" (sk-near? '(3.0 7.0 10.0 2.0) (slice vp_at 0 4)))
(assert-true "where it is in the world, not the view's" (sk-near? '(3.0 7.0 10.0) (slice vp_at 4 7)))
(assert-true "its normal turned, and not moved" (sk-near? '(0.0 1.0 0.0) (slice vp_at 7 10)))
(assert-true "and where it is on the part" (sk-near? '(1.0 2.0 3.0) (slice vp_at 10 13)))
