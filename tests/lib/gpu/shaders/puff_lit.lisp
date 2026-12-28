(report-header "Shader puff_lit: a puff, thick at its middle, going as it grows old")

(import "./shade_kit.inc")

(defq up_px (sk-pixel "puff_lit"))
(defun up-at (local shade fade &rest vals)
	(sk-lit up_px (cat vals (list (list 'local local) (list 'shade shade) (list 'fade fade))
		'((colour (0.8 0.4 0.2)) (light (0.5 1.0 0.5)) (most 0.6)))))
(defq +up_middle ''(0.0 0.0 0.0))

(assert-true "it is seen through" (shader-seen (first up_px)))
(assert-true "new, at its middle, its colour, as thick as it gets" (sk-near? '(0.8 0.4 0.2 0.6) (up-at +up_middle 0.0 1.0)))
(assert-true "none at the edge of its circle, whichever way out" (every (# (sk-near? 0.0 (last (up-at %0 0.0 1.0))))
	'((0.5 0.0 0.0) (0.0 0.5 0.0) (0.0 -0.5 0.0) (-0.36 0.36 0.0) (0.0 1.0 0.0))))
;the edge fades over 0.35: half of that in, half as thick
(assert-true "feathered in from it" (sk-near? 0.3 (last (up-at '(0.325 0.0 0.0) 0.0 1.0))))
(assert-true "it goes evenly" (sk-near? '(0.45 0.3 0.0) (map (# (last (up-at +up_middle 0.0 %0))) '(0.75 0.5 0.0))))
(assert-true "or is held and then goes, by its age squared" (sk-near? '(0.5625 0.45 0.0)
	(map (# (last (up-at +up_middle 0.0 %0 '(hold 1.0)))) '(0.75 0.5 0.0))))
(assert-true "lit, its colour in the light, each piece its own shade" (and
	(sk-near? '(0.3 0.3 0.075 0.6) (up-at +up_middle 0.0 1.0 '(lit 1.0) '(vary 0.25)))
	(sk-near? '(0.4 0.4 0.1 0.6) (up-at +up_middle 1.0 1.0 '(lit 1.0) '(vary 0.25)))))
(assert-true "every GPU's language has it, of either depth"
	(and (sk-langs "particle_vertex" "puff_lit") (sk-langs "particle_reversed_vertex" "puff_lit")))
