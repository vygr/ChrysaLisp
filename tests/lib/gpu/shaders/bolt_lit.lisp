(report-header "Shader bolt_lit: a bolt of light, white hot where it faces the eye")

(import "./shade_kit.inc")

(defq lb_px (sk-pixel "bolt_lit"))
(defun lb-at (colour facing z tip)
	;the eye along x from the place
	(sk-lit lb_px (list (list 'colour colour) (list 'facing facing) (list 'local (list 0.0 0.0 z))
		(list 'tip tip) '(place (1.0 2.0 3.0)) '(eye (9.0 2.0 3.0)))))
(defq +lb_dim ''(0.2 0.4 0.5) +lb_full ''(1.0 0.5 0.1) +lb_face ''(2.0 0.0 0.0) +lb_edge ''(0.0 3.0 0.0))

(assert-true "edge on its colour, a little brighter" (sk-near? '(0.26 0.52 0.65 1.0) (lb-at +lb_dim +lb_edge -0.5 0.0)))
(assert-true "at full, facing the eye, white" (sk-near? '(1.0 1.0 1.0 1.0) (lb-at +lb_full +lb_face -0.5 0.0)))
;half as bright is a sixteenth of the way to white
(assert-true "a dim one keeps its hue" (sk-near? '(0.3063 0.55 0.6719 1.0) (lb-at +lb_dim +lb_face -0.5 0.0)))
(assert-true "its back as its front" (sk-near? (lb-at +lb_dim +lb_face -0.5 0.0) (lb-at +lb_dim '(-1.0 0.0 0.0) -0.5 0.0)))
(assert-true "in flight, white at its head seen from any way" (sk-near? '(1.0 1.0 1.0 1.0) (lb-at +lb_full +lb_edge 0.0 1.0)))
(assert-true "and its colour at its tail" (sk-near? '(1.0 0.65 0.13 1.0) (lb-at +lb_full +lb_edge -1.0 1.0)))
(assert-true "with a quarter of the white where it faces the eye" (sk-near? '(1.0 0.7375 0.3475 1.0) (lb-at +lb_full +lb_face -1.0 1.0)))
(assert-true "a missile the other way round" (and
	(sk-near? '(1.0 1.0 1.0 1.0) (lb-at +lb_full +lb_edge -1.0 -1.0))
	(sk-near? '(1.0 0.65 0.13 1.0) (lb-at +lb_full +lb_edge 0.0 -1.0))))
(assert-true "every GPU's language has it" (sk-langs "part_vertex" "bolt_lit"))
