(report-header "Shader shiny_lit: a surface lit, and a white spot half way from the light to the eye")

(import "./shade_kit.inc")

(defq yl_px (sk-pixel "shiny_lit"))
(defun yl-at (color facing eye)
	(sk-lit yl_px (list (list 'color color) (list 'facing facing) (list 'eye eye))))

;the light is from -1 1 1
;up is 0.5774 of the way to the light: 0.22 and 0.8 of that
(assert-list-eq "turned away, a little of its colour, more as it is turned to it" '(:t :t) (list
	(if (sk-near? '(0.11 0.22 0.044 0.5) (yl-at '(0.5 1.0 0.2 0.5) '(1.0 -1.0 -1.0) '(0.0 0.0 3.0))) :t)
	(if (sk-near? '(0.341 0.6819 0.1364 1.0) (yl-at '(0.5 1.0 0.2 1.0) '(0.0 2.0 0.0) '(0.0 0.0 -1.0))) :t)))
(assert-list-eq "the spot is white, whatever the colour, where the face is half way between the two, and is small, never over white" '(:t :t :t :t) (list
	(if (sk-near? '(0.9 0.9 0.9 1.0) (yl-at '(0.0 0.0 0.0 1.0) '(-1.0 1.0 1.0) '(-2.0 2.0 2.0))) :t)
	(> (first (yl-at '(0.0 0.0 0.0 1.0) '(-0.5774 0.5774 1.5774) '(0.0 0.0 5.0))) 0.89)
	(< (first (yl-at '(0.0 0.0 0.0 1.0) '(-1.0 1.0 1.0) '(0.0 0.0 5.0))) 0.02)
	(if (sk-near? '(1.0 1.0 1.0 1.0) (yl-at '(0.5 0.5 0.5 1.0) '(-1.0 1.0 1.0) '(-1.0 1.0 1.0))) :t)))
