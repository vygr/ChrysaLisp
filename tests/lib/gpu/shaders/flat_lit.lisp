(report-header "Shader flat_lit: a part of the one colour")

(import "./shade_kit.inc")

(defq tl_px (sk-pixel "flat_lit"))
(assert-true "its colour, solid, however it is turned" (every (# (sk-near? '(0.25 0.5 0.75 1.0)
		(sk-lit tl_px (list '(colour (0.25 0.5 0.75)) (list 'facing %0) '(place (1.0 2.0 3.0)) '(local (0.1 0.2 0.3))))))
	'((0.0 0.0 1.0) (0.0 0.0 -1.0) (0.0 0.0 0.0))))
(assert-true "every GPU's language has it, of either depth"
	(and (sk-langs "part_vertex" "flat_lit") (sk-langs "part_reversed_vertex" "flat_lit")))
