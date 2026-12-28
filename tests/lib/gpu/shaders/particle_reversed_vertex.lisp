(report-header "Shader particle_reversed_vertex: particles, in a frame whose depth is reversed")

(import "./shade_kit.inc")
(import "lib/gpu/kinds.inc")

(defq rq_native (sk-vertex "particle_reversed_vertex")
	;the top of a puff of size 0.5, a second into the two it lasts
	rq_at (first (sk-place rq_native (list (cat '(0.0 1.0 0.0  0.0 0.0 1.0) (list (n2q +particle_puff)) '(1.0 2.0 3.0  0.0 0.0 0.0  0.0 0.0 1.0  0.0 0.5 0.0)))
		(list (list 'lens +sk_unity) '(eye (1.0 2.0 13.0)) '(right (1.0 0.0 0.0)) '(up (0.0 1.0 0.0)) '(seconds 1.0) '(life 2.0)))))
(assert-true "a puff's top, facing the eye, half gone" (sk-near? '(1.0 3.0 3.0 1.0  1.0 3.0 3.0  0.0 0.0 1.0  0.0 1.0 0.0  0.5) (slice rq_at 0 14)))
(assert-true "it says its depth is reversed, and particle_vertex does not"
	(and (shader-reversed (first rq_native)) (not (shader-reversed (shader-load (sk-file "particle_vertex"))))))
(assert-true "it is particle_vertex, form for form, but for that" (sk-same? "particle_vertex" "particle_reversed_vertex"))
