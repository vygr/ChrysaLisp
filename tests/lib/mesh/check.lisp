(report-header "Mesh checks: what is open, turned wrong or fights, of meshes made by hand; slopes, folds, hairs and horns are in lib/mesh/sweep")
(import "lib/mesh/check.inc")
(import "lib/consts/numbers.inc")

;a vertex its place, 1, its normal and a kind
(defq +mc_kind 7 +mc_stride 8 +mc_up ''(0 1 0) +mc_down ''(0 -1 0))
(defun mc-mesh (tris &optional n kind)
	; (mc-mesh tris [n kind]) -> doubles
	(setd n +mc_up kind 0)
	(defq out (doubles))
	(each (lambda (tri) (each (lambda (p) (each (# (push out (n2d %0))) (cat p '(1) n (list kind)))) tri)) tris)
	out)

;a triangle on the ground, counter clockwise seen from above
(defq mc_one '((0 0 0) (0 0 2) (2 0 0)) mc_tri (mc-mesh (list mc_one)))
(assert-list-eq "a triangle's way out is as long as twice its area" '(0 4 0) (map (const n2i) (mesh-turn mc_tri 0 +mc_stride)))
(assert-list-eq "alone all its edges are open, the same one twice, each is had twice the one way, and with its other side, closed, nothing, nothing open" '((3 0) (3 3) (0 0) (0 0)) (list
	(mesh-edges mc_tri +mc_stride)
	(mesh-edges (mc-mesh (list mc_one mc_one)) +mc_stride)
	(mesh-edges (mc-mesh (list mc_one (reverse mc_one))) +mc_stride)
	(mesh-edges (doubles) +mc_stride)))
(assert-list-eq "against it, at right angles to it is neither" '(1 0) (list
	(mesh-misturned (mc-mesh (list mc_one) +mc_down) +mc_stride)
	(mesh-misturned (mc-mesh (list mc_one) '(1 0 0)) +mc_stride)))

;three places in a line
(defq mc_line (mc-mesh '(((0 0 0) (1 0 0) (2 0 0)))))
(assert-true "a triangle in a line is flat, one that is not is not"
	(and (mesh-flat? mc_line 0 +mc_stride) (not (mesh-flat? mc_tri 0 +mc_stride))))
(assert-list-eq "and is not counted, nor has it a slope" '((0 0) :nil) (list
	(mesh-edges mc_line +mc_stride)
	(mesh-slope mc_line 0 +mc_stride)))

;places the one within a tenth of a millimetre, a hair over 0 or under
(defun mc-at (x) (mesh-place (doubles +double_1 x +double_3) 0 3))
(assert-list-eq "a place a hundredth of a millimetre off is the one, a millimetre off is another" (list (mc-at +double_0) :t) (list
	(mc-at (/ +double_-1 (const (n2d 100000))))
	(nql (mc-at +double_0) (mc-at (/ +double_1 (const (n2d 1000)))))))

;a square of four round its middle, and with one of them out: two edges
;have an end inside its border and nothing over them
(defq mc_fan '(((0 0 0) (0 0 2) (1 0 1)) ((0 0 2) (2 0 2) (1 0 1)) ((2 0 2) (2 0 0) (1 0 1)) ((2 0 0) (0 0 0) (1 0 1)))
	mc_gap (mc-mesh (rest mc_fan)))
(defun mc-inside (verts &optional hole) (mesh-open-inside verts +mc_stride +double_0 +double_0 +double_2 +double_2 hole))
(assert-list-eq "a square's border is not open inside it, a triangle out of it is, but not where the surface has a hole" '(0 2 0) (list
	(mc-inside (mc-mesh mc_fan))
	(mc-inside mc_gap)
	(mc-inside mc_gap (lambda (a b) :t))))

;two in the one plane, one over the other, of two kinds
(defun mc-pair (tri n kind) (mesh-fights (cat mc_tri (mc-mesh (list tri) n kind)) +mc_stride +mc_kind))
(assert-list-eq "two kinds in one place fight, of the one kind they do not, nor facing the other way, nor a metre over it" '(1 0 0 0) (list
	(mc-pair mc_one +mc_up 1)
	(mc-pair mc_one +mc_up 0)
	(mc-pair (reverse mc_one) +mc_down 1)
	(mc-pair '((0 1 0) (0 1 2) (2 1 0)) +mc_up 1)))
