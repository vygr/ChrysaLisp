(report-header "Shader mesh_matte: a face lit with no highlight, its colour all it is")

(import "./shade_kit.inc")

(defq am_px (sk-pixel "mesh_matte"))
(defun am-at (color facing fade)
	(sk-lit am_px (list (list 'color color) (list 'facing facing) (list 'fade fade))))

(assert-true "turned away, a quarter and half of what is left so far off"
	(sk-near? '(0.2 0.1 0.05 0.5) (am-at '(0.4 0.2 0.1 0.5) '(1.0 -1.0 -1.0) 0.5)))
;the light is 0.9526 long: 0.25 and a half of 0.9763
(assert-true "to the light, more of the same colour" (sk-near? '(0.2953 0.1476 0.0738 1.0) (am-at '(0.4 0.2 0.1 1.0) '(-2.0 2.0 2.0) 0.5)))
(assert-true "black is black, in any light" (sk-near? '(0.0 0.0 0.0 1.0) (am-at '(0.0 0.0 0.0 1.0) '(-1.0 1.0 1.0) 1.0)))
(assert-true "never over white" (sk-near? '(1.0 0.6131 0.0 1.0) (am-at '(0.9 0.5 0.0 1.0) '(-1.0 1.0 1.0) 1.0)))
(assert-true "every GPU's language has it" (sk-langs "mesh_vertex" "mesh_matte"))
