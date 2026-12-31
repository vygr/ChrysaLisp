(report-header "Shader puff_lit: a puff, thick at its middle, going as it grows old")

(import "./shade_kit.inc")

(defq up_px (sk-pixel "puff_lit"))
(defun up-at (local shade fade &rest vals)
	(sk-lit up_px (cat vals (list (list 'local local) (list 'shade shade) (list 'fade fade))
		'((colour (0.8 0.4 0.2)) (light (0.5 1.0 0.5)) (most 0.6)))))
(defq +up_middle ''(0.0 0.0 0.0))

(assert-list-eq "it is seen through, new, at its middle, its colour, as thick as it gets, none at the edge of its circle, whichever way out" '(:t :t :t) (list
	(if (shader-seen (first up_px)) :t)
	(if (sk-near? '(0.8 0.4 0.2 0.6) (up-at +up_middle 0.0 1.0)) :t)
	(if (every (# (sk-near? 0.0 (last (up-at %0 0.0 1.0))))
	'((0.5 0.0 0.0) (0.0 0.5 0.0) (0.0 -0.5 0.0) (-0.36 0.36 0.0) (0.0 1.0 0.0))) :t)))
;the edge fades over 0.35: half of that in, half as thick
(assert-list-eq "feathered in from it, it goes evenly, or is held and then goes, by its age squared" '(:t :t :t) (list
	(if (sk-near? 0.3 (last (up-at '(0.325 0.0 0.0) 0.0 1.0))) :t)
	(if (sk-near? '(0.45 0.3 0.0) (map (# (last (up-at +up_middle 0.0 %0))) '(0.75 0.5 0.0))) :t)
	(if (sk-near? '(0.5625 0.45 0.0)
	(map (# (last (up-at +up_middle 0.0 %0 '(hold 1.0)))) '(0.75 0.5 0.0))) :t)))
(assert-true "lit, its colour in the light, each piece its own shade" (and
	(sk-near? '(0.3 0.3 0.075 0.6) (up-at +up_middle 0.0 1.0 '(lit 1.0) '(vary 0.25)))
	(sk-near? '(0.4 0.4 0.1 0.6) (up-at +up_middle 1.0 1.0 '(lit 1.0) '(vary 0.25)))))
