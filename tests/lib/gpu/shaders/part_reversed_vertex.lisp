(report-header "Shader part_reversed_vertex: a part, in a frame whose depth is reversed")

(import "./shade_kit.inc")

(defq rp_prog (shader-load (sk-file "part_reversed_vertex")))
(assert-list-eq "it says its depth is reversed, and is part_vertex form for form but for that" '(:t :t)
	(list (if (shader-reversed rp_prog) :t) (if (sk-same? "part_vertex" "part_reversed_vertex") :t)))
