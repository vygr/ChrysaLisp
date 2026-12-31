(report-header "Shader particle_reversed_vertex: particles, in a frame whose depth is reversed")

(import "./shade_kit.inc")
(defq rq_prog (shader-load (sk-file "particle_reversed_vertex")))
(assert-list-eq "it says its depth is reversed, and is particle_vertex form for form but for that" '(:t :t)
	(list (if (shader-reversed rq_prog) :t) (if (sk-same? "particle_vertex" "particle_reversed_vertex") :t)))
