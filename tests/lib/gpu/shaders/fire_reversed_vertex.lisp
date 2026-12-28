(report-header "Shader fire_reversed_vertex: a fire, in a frame whose depth is reversed")

(import "./shade_kit.inc")

;a corner of the square, its normal and its form, then a fire at 1 2 3, how
;big, how hot and its own number
(defq rf_native (sk-vertex "fire_reversed_vertex"))
(defun rf-at (x y eye big heat)
	(first (sk-place rf_native (list (list x y 0.0  0.0 0.0 1.0  0.0  1.0 2.0 3.0  big heat 0.25))
		(list (list 'lens +sk_unity) (list 'eye eye)))))

;the eye along z and up: across is x, the up of the world still its up
(assert-true "its top right, as fire_vertex has it" (sk-near? '(2.2 5.0 3.0 1.0  1.0 1.0  1.0 0.25) (rf-at 1.0 1.0 '(1.0 9.0 13.0) 2.0 1.0)))
(assert-true "it says its depth is reversed, and fire_vertex does not"
	(and (shader-reversed (first rf_native)) (not (shader-reversed (shader-load (sk-file "fire_vertex"))))))
(assert-true "it is fire_vertex, form for form, but for that" (sk-same? "fire_vertex" "fire_reversed_vertex"))
(assert-true "every GPU's language has it" (sk-langs "fire_reversed_vertex" "fire_lit"))
