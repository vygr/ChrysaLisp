(report-header "Shader mesh_lit: a face lit, a highlight where it is turned to the light")

(import "./shade_kit.inc")

(defq hl_px (sk-pixel "mesh_lit"))
(defun hl-at (color facing fade)
	(sk-lit hl_px (list (list 'color color) (list 'facing facing) (list 'fade fade))))

(assert-list-eq "turned away, a quarter of its colour and what is left of it so far off, the less the further" '(:t :t) (list
	(if (sk-near? '(0.3 0.15 0.075 0.5) (hl-at '(0.4 0.2 0.1 0.5) '(1.0 -1.0 -1.0) 0.5)) :t)
	(if (sk-near? '(0.1 0.05 0.025 1.0) (hl-at '(0.4 0.2 0.1 1.0) '(1.0 -1.0 -1.0) 0.0)) :t)))
;the light is 0.55 each way, its length squared 0.9075, and that cubed 0.7474
(assert-list-eq "to the light, a highlight that is white, never over white" '(:t :t) (list
	(if (sk-near? '(1.0 0.8974 0.8224 1.0) (hl-at '(0.4 0.2 0.1 1.0) '(-3.0 3.0 3.0) 0.5)) :t)
	(if (sk-near? '(1.0 1.0 1.0 1.0) (hl-at '(1.0 1.0 1.0 1.0) '(-1.0 1.0 1.0) 0.5)) :t)))
