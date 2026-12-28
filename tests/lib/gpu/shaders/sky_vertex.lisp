(report-header "Shader sky_vertex: a sky's corners, behind all else, of either depth")

(import "./shade_kit.inc")

(defq vk_verts '((-1.0 -1.0) (1.0 0.5)) vk_native (sk-vertex "sky_vertex") vk_back (sk-vertex "sky_reversed_vertex"))
(assert-true "a corner is where it is given, just in front of the far end, and handed on"
	(every (const sk-near?) '((-1.0 -1.0 0.9999 1.0 -1.0 -1.0) (1.0 0.5 0.9999 1.0 1.0 0.5)) (sk-place vk_native vk_verts '())))
(assert-true "not at the far end nor past it, where it would not be drawn" (every (# (< (third %0) 1.0)) (sk-place vk_native vk_verts '())))
(assert-true "the other is of a reversed depth, this not" (and (shader-reversed (first vk_back)) (not (shader-reversed (first vk_native)))))
(assert-true "just over 0 there, the far end of a reversed depth, its corners the same" (every (lambda (a b)
		(and (< 0.0 (third a) 0.0001) (sk-near? (slice a 3 6) (slice b 3 6))))
	(sk-place vk_back vk_verts '()) (sk-place vk_native vk_verts '())))
