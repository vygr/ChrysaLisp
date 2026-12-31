(report-header "GPU: a reversed depth, 1 near to 0 far, (defreversed)")

(import "gui/lisp.inc")
(import "lib/gpu/vp.inc")
(import "lib/gpu/msl.inc")
(import "lib/gpu/spirv.inc")
(import "lib/mesh/mesh.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/consts/numbers.inc")

(defun tr-corners (mesh)
	;a mesh as the shaders want it, a vertex of its own for each corner of
	;each face, with the normal of the face
	(defq verts (. mesh :get_verts) norms (. mesh :get_norms) out (list (slice verts 0 0)))
	(each (lambda ((i0 i1 i2 in))
			(defq n (slice norms (* in 3) (* (inc in) 3)))
			(each (# (push out (slice verts (* %0 4) (* (inc %0) 4)) n)) (list i0 i1 i2)))
		(partition (. mesh :get_tris) 4))
	(apply (const cat) out))

(defun tr-pixels (pixmap size)
	(defq stream (memory-stream))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* size size 4)))

(defun tr-frame (vertex lens)
	;the sphere and the torus, the one through the other, by one task
	(defq canvas (Canvas tr_size tr_size) pixmap (getf canvas +canvas_pixmap 0)
		depth (shader-vp-depth tr_size tr_size) pipeline (shader-vp-pipeline vertex tr_pixel))
	(each (lambda (mesh model colour)
			(shader-vp-draw-tris pipeline mesh (reduce! (# (push %0 (!))) '() (nums) 0 (/ (length mesh) 7))
				pixmap depth (list (list 'model model) (list 'lens lens)) (list (list 'color colour)) :t))
		tr_meshes tr_models '((1.0 0.2 0.2 1.0) (0.2 1.0 0.3 1.0)))
	(tr-pixels pixmap tr_size))

(defq tr_size 96 tr_pixel (shader-load "lib/gpu/shaders/mesh_lit.shader")
	tr_depth (shader-load "tests/gpu/test_depth_vertex.shader")
	tr_reversed (shader-load "tests/gpu/test_reversed_vertex.shader")
	tr_meshes (list (tr-corners (Mesh-sphere +double_1/2 8)) (tr-corners (Mesh-torus +double_1 +double_1/3 8)))
	tr_models (list (mat4x4-mul (mat4x4-translate (const (n2d 0.3)) +double_0 (const (n2d -2.2))) (mat4x4-rotx (const (n2d 0.4))))
		(mat4x4-mul (mat4x4-translate +double_-1/5 +double_1/10 (const (n2d -2.4))) (mat4x4-rotx (const (n2d 1.1))))))

;which way each is
(assert-list-eq "a vertex shader with (defreversed) is reversed, one without is not, nor is a pixel shader" '(:t :nil :nil) (list
	(if (shader-reversed tr_reversed) :t)
	(shader-reversed tr_depth)
	(shader-reversed tr_pixel)))

;the lens: z over w 1 at the near plane and 0 at the far
(defq tr_lens (view-lens +double_1/2 +double_1/2 +double_1 +double_6 :reversed))
(assert-list-eq "reversed, 1 at the near plane and 0 at the far: the places where it is not" '() (filter (lambda ((d want))
	(> (abs (- (/ (+ (* (elem-get tr_lens 10) (neg d)) (elem-get tr_lens 11)) d) want)) (const (n2d 0.001))))
	(list (list +double_1 +double_1) (list +double_6 +double_0))))
(defq tr_plain (view-lens +double_1/2 +double_1/2 +double_1 +double_6))
(assert-eq "and the rest of it the lens's" (slice tr_plain 0 10) (slice tr_lens 0 10))

;each GPU's text hands the reversed depth on as it is
(bind '(tr_msl_v _) (shader-msl-pair tr_reversed tr_pixel))
(bind '(tr_msl_d _) (shader-msl-pair tr_depth tr_pixel))
(assert-list-eq "MSL, reversed, as it is, MSL, not, made 0 to 1" '(:t :t) (list
	(if (found? tr_msl_v "out.position = p;") :t)
	(if (found? tr_msl_d "(p.z + p.w) * 0.5") :t)))
(bind '(tr_spv_v _) (shader-spirv-pair tr_reversed tr_pixel))
(bind '(tr_spv_d _) (shader-spirv-pair tr_depth tr_pixel))
(assert-true "SPIR-V, reversed, shorter by the sum" (< (length tr_spv_v) (length tr_spv_d)))

;with no GPU: the two drawn through each other, the same frame either way
(defq tr_frame (tr-frame tr_depth tr_plain))
(assert-true "the frame is a picture"
	(> (reduce! (# (if (/= (get-uint tr_frame (<< (!) 2)) 0) (inc %0) %0)) '() 0 0 (>> (length tr_frame) 2)) 1000))
(assert-eq "the frame drawn reversed is the same" tr_frame (tr-frame tr_reversed tr_lens))

