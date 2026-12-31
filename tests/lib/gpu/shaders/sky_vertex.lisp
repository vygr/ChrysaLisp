(report-header "Shader sky_vertex: a sky's corners, behind all else, of either depth")

(import "./shade_kit.inc")

(defq vk_verts '((-1.0 -1.0) (1.0 0.5)) vk_native (sk-vertex "sky_vertex") vk_back (sk-vertex "sky_reversed_vertex"))
(assert-list-eq "a corner is where it is given, just in front of the far end, and handed on, not at the far end nor past it, where it would not be drawn" '(:t :t) (list
	(if (every (const sk-near?) '((-1.0 -1.0 0.9999 1.0 -1.0 -1.0) (1.0 0.5 0.9999 1.0 1.0 0.5)) (sk-place vk_native vk_verts '())) :t)
	(if (every (# (< (third %0) 1.0)) (sk-place vk_native vk_verts '())) :t)))
(assert-list-eq "the other is of a reversed depth, this not, just over 0 there, the far end of a reversed depth, its corners the same" '(:t :t) (list
	(and (shader-reversed (first vk_back)) (not (shader-reversed (first vk_native))) :t)
	(if (every (lambda (a b)
		(and (< 0.0 (third a) 0.0001) (sk-near? (slice a 3 6) (slice b 3 6))))
	(sk-place vk_back vk_verts '()) (sk-place vk_native vk_verts '())) :t)))
