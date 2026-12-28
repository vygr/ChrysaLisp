(report-header "Shader shiny_vertex: a vertex, its normal and the way from it to the eye")

(import "./shade_kit.inc")

(defq hy_native (sk-vertex "shiny_vertex")
	hy_at (first (sk-place hy_native '((1.0 2.0 3.0 1.0  1.0 0.0 0.0)) (list (list 'model +sk_model) (list 'lens +sk_lens)))))
(assert-true "it is placed by its object's matrix and then the view's" (sk-near? '(3.0 7.0 10.0 2.0) (slice hy_at 0 4)))
(assert-true "its normal is turned, and not moved" (sk-near? '(0.0 1.0 0.0) (slice hy_at 4 7)))
(assert-true "the eye is at 0, back from where it is in the scene" (sk-near? '(-3.0 -7.0 -10.0) (slice hy_at 7 10)))
(assert-true "every GPU's language has it" (sk-langs "shiny_vertex" "shiny_lit"))
