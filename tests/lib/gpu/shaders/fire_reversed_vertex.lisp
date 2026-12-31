(report-header "Shader fire_reversed_vertex: a fire, in a frame whose depth is reversed")

(import "./shade_kit.inc")

(defq rf_prog (shader-load (sk-file "fire_reversed_vertex")))
(assert-list-eq "it says its depth is reversed, and is fire_vertex form for form but for that" '(:t :t)
	(list (if (shader-reversed rf_prog) :t) (if (sk-same? "fire_vertex" "fire_reversed_vertex") :t)))
