(report-header "Shader mesh_matte: a face lit with no highlight, its colour all it is")

(import "./shade_kit.inc")

(defq am_px (sk-pixel "mesh_matte"))
(defun am-at (color facing fade)
	(sk-lit am_px (list (list 'color color) (list 'facing facing) (list 'fade fade))))

;the light is 0.9526 long: 0.25 and a half of 0.9763
(assert-list-eq "turned away, a quarter and half of what is left so far off, to the light, more of the same colour" '(:t :t) (list
	(if (sk-near? '(0.2 0.1 0.05 0.5) (am-at '(0.4 0.2 0.1 0.5) '(1.0 -1.0 -1.0) 0.5)) :t)
	(if (sk-near? '(0.2953 0.1476 0.0738 1.0) (am-at '(0.4 0.2 0.1 1.0) '(-2.0 2.0 2.0) 0.5)) :t)))
(assert-list-eq "black is black, in any light, never over white" '(:t :t) (list
	(if (sk-near? '(0.0 0.0 0.0 1.0) (am-at '(0.0 0.0 0.0 1.0) '(-1.0 1.0 1.0) 1.0)) :t)
	(if (sk-near? '(1.0 0.6131 0.0 1.0) (am-at '(0.9 0.5 0.0 1.0) '(-1.0 1.0 1.0) 1.0)) :t)))
