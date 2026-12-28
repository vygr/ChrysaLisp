(report-header "Meshes: the balls, rings and cylinders are closed, faced out and of the size they are said to be")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/check.inc")
(import "lib/consts/numbers.inc")

(defq +mm_stride 7 +mm_near (/ +double_1 (n2d 10000)))
(defun mm-corners (mesh)
	; (mm-corners mesh) -> doubles
	;each corner of its triangles, its vertex, 1, and the normal of the face
	(defq verts (nums-convert (. mesh :get_verts) (doubles)) norms (nums-convert (. mesh :get_norms) (doubles)) out (list (doubles)))
	(each (lambda ((i0 i1 i2 in))
			(defq n (slice norms (* in +vec3_size) (* (inc in) +vec3_size)))
			(each (# (push out (slice verts (* %0 +vec4_size) (* (inc %0) +vec4_size)) n)) (list i0 i1 i2)))
		(partition (. mesh :get_tris) +tri_size))
	(apply (const cat) out))
(defun mm-volume (corners)
	; (mm-volume corners) -> double
	;what a closed mesh holds, less than 0 if it is inside out
	(/ (reduce (lambda (sum tri)
			(bind '(a b c) (map (# (slice %0 0 3)) (partition tri +mm_stride)))
			(+ sum (nums-dot a (vec-cross-3d b c))))
		(partition corners (* 3 +mm_stride)) +double_0) +double_6))
(defun mm-counts (mesh)
	(list (/ (length (. mesh :get_verts)) +vec4_size) (/ (length (. mesh :get_tris)) +tri_size)))
(defun mm-closed (name mesh)
	(defq corners (mm-corners mesh))
	(assert-list-eq (cat name ": closed") '(0 0) (mesh-edges corners +mm_stride))
	(assert-eq (cat name ": its normals the way its faces go") 0 (mesh-misturned corners +mm_stride)))

;of n rings of 2n and two ends, Euler's V - E + F is 2 of a ball, and 0 of
;a ring, E three halves of F
(defq mm_ball (Mesh-sphere +double_2 8) mm_ring (Mesh-torus +double_2 +double_1/2 8) mm_can (Mesh-cylinder +double_1 +double_2 4))
(assert-list-eq "a ball of 8, 7 rings of 16 and two ends" '(114 224) (mm-counts mm_ball))
(assert-list-eq "a ring of 8 by 16" '(128 256) (mm-counts mm_ring))
(assert-list-eq "a cylinder of 4 sides" '(10 16) (mm-counts mm_can))
(mm-closed "a ball" mm_ball)
(mm-closed "a ring" mm_ring)
(mm-closed "a cylinder" mm_can)
(assert-true "each of a ball's vertices is its radius out"
	(every (# (< (abs (- (vec-length (nums-convert (slice %0 0 3) (doubles))) +double_2)) +mm_near)) (partition (. mm_ball :get_verts) +vec4_size)))
;a cylinder of 4 sides, a square 2 across its corners, is 2 by 2 high
(assert-true "a cylinder of four sides holds 4" (< (abs (- (mm-volume (mm-corners mm_can)) +double_4)) +mm_near))
;2 pi^2 R r^2 is 9.87 and 4/3 pi r^3 is 33.5, what is cut across is less
(assert-true "a ball and a ring hold something under what they are of, faced out"
	(and (< (const (n2d 30)) (mm-volume (mm-corners mm_ball)) (const (n2d 33.5)))
		(< +double_8 (mm-volume (mm-corners mm_ring)) (const (n2d 9.87)))))

;a field's surface, closed too, its vertices welded
(defclass Mm-ball (size) (Iso-field size)
	(defmethod :field (x y z) (- (iso-len3 x y z) (const (n2d 0.7)))))
(mm-closed "a ball of a field" (Mesh-iso (Mm-ball 6) +double_0))

;two triangles of a square, each its own corners: normals worked out, then
;the four places and the one normal kept, each triangle where it was
(defq mm_square (Mesh))
(def mm_square :verts (apply (const floats) (map (const n2f) '(0 0 0 1 1 0 0 1 1 1 0 1 0 0 0 1 1 1 0 1 0 1 0 1)))
	:tris (nums 0 1 2 0 3 4 5 0))
(. mm_square :normals)
(assert-list-eq "a normal for each face" (map (const n2f) '(0 0 1 0 0 1)) (. mm_square :get_norms))
(assert-list-eq "and each face has its own" '(0 1 2 0 3 4 5 1) (. mm_square :get_tris))
(. mm_square :optimise)
(assert-list-eq "optimised, a place is there the once" '(4 2) (mm-counts mm_square))
(assert-list-eq "its faces of those, and of the one normal" '(0 1 2 0 0 2 3 0) (. mm_square :get_tris))

;a mesh as a child sends it, the bytes of its numbers one after another
(defun mm-bytes (v n) (obj-set (str-alloc (* (length v) n)) +str_data (* (length v) n) v))
(defq mm_send (list (. mm_can :get_verts) (. mm_can :get_norms) (. mm_can :get_tris)) mm_sent (Mesh-data 10 (/ (length (second mm_send)) +vec3_size) 16
		(apply (const cat) (map mm-bytes mm_send (list +int_size +int_size +long_size)))))
(assert-true "a mesh sent is the one there was" (every (const eql) mm_send
	(list (. mm_sent :get_verts) (. mm_sent :get_norms) (. mm_sent :get_tris))))
