(report-header "Shader moon_lit: the moon seen through its sky, lit where the sun is on it")

(import "./shade_kit.inc")

(defq lm_px (sk-pixel "moon_lit") lm_map (sk-picture 2 +argb_white +argb_red))
(defun lm-at (facing rise bright u)
	(sk-lit lm_px (list (list 'facing facing) (list 'rise rise) (list 'bright bright) (list 'uv (list u 0.5))
		(list 'surface (sk-pixmap lm_map)) '(sun (0.0 0.0 1.0)) '(haze (0.5 0.4 0.3)) '(above (0.1 0.2 0.3)))))

(assert-list-eq "its dark side is the sky's own, the blue high up, and the haze low down" '(:t :t) (list
	(if (sk-near? '(0.1 0.2 0.3 1.0) (lm-at '(0.0 0.0 -1.0) 1.0 1.0 0.25)) :t)
	(if (sk-near? '(0.5 0.4 0.3 1.0) (lm-at '(0.0 0.0 -1.0) 0.0 1.0 0.25)) :t)))
;high up the air lets 0.85 of its light by, low down 0.35
(assert-list-eq "its light is added to the sky, thinner low down, of its map's colour, east to the right, less as it is turned from the sun, never over white" '(:t :t :t :t :t) (list
	(if (sk-near? '(0.525 0.625 0.725 1.0) (lm-at '(0.0 0.0 2.0) 1.0 0.5 0.25)) :t)
	(if (sk-near? '(0.675 0.575 0.475 1.0) (lm-at '(0.0 0.0 2.0) 0.0 0.5 0.25)) :t)
	(if (sk-near? '(0.525 0.2 0.3 1.0) (lm-at '(0.0 0.0 2.0) 1.0 0.5 0.75)) :t)
	(if (sk-near? '(0.355 0.455 0.555 1.0) (lm-at '(0.8 0.0 0.6) 1.0 0.5 0.25)) :t)
	(if (sk-near? '(1.0 1.0 1.0 1.0) (lm-at '(0.0 0.0 1.0) 1.0 2.0 0.25)) :t)))
