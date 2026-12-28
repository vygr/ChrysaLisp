(report-header "Shader moon_vertex: a place on the moon, its map's and the way it faces")

(import "./shade_kit.inc")

(defq vo_native (sk-vertex "moon_vertex")
	vo_at (first (sk-place vo_native '((1.0 2.0 3.0  0.25 0.75)) (list (list 'model +sk_model) (list 'spin +sk_model) (list 'lens +sk_lens)))))
(assert-true "it is placed by the moon's matrix and then the view's" (sk-near? '(3.0 7.0 10.0 2.0) (slice vo_at 0 4)))
(assert-true "where on the map as it is given" (sk-near? '(0.25 0.75) (slice vo_at 4 6)))
(assert-true "it faces as it is out from the middle, turned and not moved" (sk-near? '(-2.0 1.0 3.0) (slice vo_at 6 9)))
(assert-true "moon_reversed_vertex is it, form for form, but for its depth" (sk-same? "moon_vertex" "moon_reversed_vertex"))
