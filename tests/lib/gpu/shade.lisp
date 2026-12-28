(report-header "GPU: a tile for the GPU's child, its answer and the pair it draws with")

(import "lib/gpu/shade.inc")
(import "./shaders/shade_kit.inc")

;the child itself asks for a GPU, so it is not run here
(defq de_reply (setf-> (str-alloc +shade_reply_size) (+job_reply_key 5) (+shade_reply_drawn +drawn_texture)))
(assert-list-eq "an answer is its job's key and how it was drawn" (list 5 +drawn_texture) (getf-> de_reply +job_reply_key +shade_reply_drawn))
(assert-true "its child is there" (> (age +shader_shade_child) 0))
;what a frame is drawn straight into a texture with
(defq de_vertex (shader-load +shade_vertex_file))
(assert-list-eq "its vertex file's corners are two numbers, so any pixel shader of a frame goes with it" '(((corner :vec2)) ())
	(list (shader-attrs de_vertex) (shader-varyings de_vertex)))
(assert-true "a pair in every GPU's language" (every (# (every (const nempty?) (%0 de_vertex (shader-load "tests/gpu/test_flat.shader"))))
	(list shader-glsl-pair shader-msl-pair shader-spirv-pair)))
