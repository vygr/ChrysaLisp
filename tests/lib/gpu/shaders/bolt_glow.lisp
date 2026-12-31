(report-header "Shader bolt_glow: the glow about a bolt, a capsule fading out from its edge")

(import "./shade_kit.inc")

;a strip 2 wide each side and 4 long each way, the bolt 1 wide and 3 long
;of it. Along the strip is z, 0 to -1, so its middle is -0.5
(defq gb_px (sk-pixel "bolt_glow"))
(defun gb-at (x z)
	(sk-lit gb_px (list (list 'local (list x 0.0 z)) '(colour (0.5 0.2 1.0)) '(most 0.8)
		'(half 2.0) '(len 4.0) '(seg 3.0) '(inner 1.0))))

(assert-true "it is seen through" (shader-seen (first gb_px)))
(assert-list-eq "on the bolt its colour, a little brighter, and as thick as it gets, as thick to the bolt's edge, half way out from it a quarter as thick, none at the strip's edge" '(:t :t :t :t) (list
	(if (sk-near? '(0.65 0.26 1.0 0.8) (gb-at 0.0 -0.5)) :t)
	(if (sk-near? 0.8 (last (gb-at 0.5 -0.5))) :t)
	(if (sk-near? 0.2 (last (gb-at 0.75 -0.5))) :t)
	(if (sk-near? 0.0 (last (gb-at 1.0 -0.5))) :t)))
;1 across and 1 along is the root of 2 out, 0.5858 left of the fade
(assert-list-eq "past its end it is round: straight on, a bolt's width is still its edge, and out to a corner, as far as it is that way" '(:t :t) (list
	(if (sk-near? 0.8 (last (gb-at 0.0 0.0))) :t)
	(if (sk-near? 0.2745 (last (gb-at 0.5 0.0))) :t)))
(assert-true "the same to each side and at each end"
	(and (sk-near? (gb-at 0.6 -0.1) (gb-at -0.6 -0.1)) (sk-near? (gb-at 0.6 -0.1) (gb-at 0.6 -0.9))))
