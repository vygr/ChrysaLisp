(report-header "Shader fire_vertex: a fire stood on its place, turned to the eye")

(import "./shade_kit.inc")

;a corner of the square, its normal and its form, then a fire at 1 2 3, how
;big, how hot and its own number
(defq vf_native (sk-vertex "fire_vertex"))
(defun vf-at (x y eye big heat)
	(first (sk-place vf_native (list (list x y 0.0  0.0 0.0 1.0  0.0  1.0 2.0 3.0  big heat 0.25))
		(list (list 'lens +sk_unity) (list 'eye eye)))))

;the eye along z and up: across is x, the up of the world still its up
(assert-list-eq "its top right, by how big it is, where across and up it that is, its heat and its number, its foot, a little under its place, seen along x it is across z, about a third as big with no heat" '(:t :t :t :t) (list
	(if (sk-near? '(2.2 5.0 3.0 1.0  1.0 1.0  1.0 0.25) (vf-at 1.0 1.0 '(1.0 9.0 13.0) 2.0 1.0)) :t)
	(if (sk-near? '(-0.2 1.6 3.0 1.0  -1.0 0.0  1.0 0.25) (vf-at -1.0 -1.0 '(1.0 9.0 13.0) 2.0 1.0)) :t)
	(if (sk-near? '(1.0 5.0 1.8 1.0) (slice (vf-at 1.0 1.0 '(11.0 2.0 3.0) 2.0 1.0) 0 4)) :t)
	(if (sk-near? '(1.42 3.05 3.0 1.0) (slice (vf-at 1.0 1.0 '(1.0 2.0 13.0) 2.0 0.0) 0 4)) :t)))
(assert-list-eq "no wider or narrower for an eye right over it, a fire is six numbers" '(:t 6) (list
	(if (every (# (< (abs %0) 10.0)) (vf-at 1.0 1.0 '(1.0 9.0 3.0) 2.0 1.0)) :t)
	(reduce (# (+ %0 (shader-size (second %1)))) (shader-instances (first vf_native)) 0)))
