(report-header "Shader frame_vertex: the corners of a frame, each where it is given")

(import "./shade_kit.inc")

(defq vm_native (sk-vertex "frame_vertex"))
(assert-list-eq "a corner is where it is, at the middle of the depth" '((-1.0 -1.0 0.0 1.0) (1.0 -1.0 0.0 1.0) (0.5 1.0 0.0 1.0))
	(sk-place vm_native '((-1.0 -1.0) (1.0 -1.0) (0.5 1.0)) '()))
(assert-list-eq "a vertex is its corner, and hands on nothing" '(((corner :vec2)) ())
	(list (shader-attrs (first vm_native)) (shader-varyings (first vm_native))))
