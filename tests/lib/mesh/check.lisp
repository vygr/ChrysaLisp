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
(assert-list-eq "alone all its edges are open" '(3 0) (mesh-edges mc_tri +mc_stride))
(assert-list-eq "the same one twice, each is had twice the one way" '(3 3)
	(mesh-edges (mc-mesh (list mc_one mc_one)) +mc_stride))
(assert-list-eq "and with its other side, closed" '(0 0)
	(mesh-edges (mc-mesh (list mc_one (reverse mc_one))) +mc_stride))
(assert-list-eq "nothing, nothing open" '(0 0) (mesh-edges (doubles) +mc_stride))
(assert-eq "turned as its normal says" 0 (mesh-misturned mc_tri +mc_stride))
(assert-eq "against it" 1 (mesh-misturned (mc-mesh (list mc_one) +mc_down) +mc_stride))
(assert-eq "at right angles to it is neither" 0 (mesh-misturned (mc-mesh (list mc_one) '(1 0 0)) +mc_stride))

;three places in a line
(defq mc_line (mc-mesh '(((0 0 0) (1 0 0) (2 0 0)))))
(assert-true "a triangle in a line is flat, one that is not is not"
	(and (mesh-flat? mc_line 0 +mc_stride) (not (mesh-flat? mc_tri 0 +mc_stride))))
(assert-list-eq "and is not counted" '(0 0) (mesh-edges mc_line +mc_stride))
(assert-eq "nor has it a slope" :nil (mesh-slope mc_line 0 +mc_stride))

;places the one within a tenth of a millimetre, a hair over 0 or under
(defun mc-at (x) (mesh-place (doubles +double_1 x +double_3) 0 3))
(assert-eq "a place a hundredth of a millimetre off is the one" (mc-at +double_0) (mc-at (/ +double_-1 (const (n2d 100000)))))
(assert-true "a millimetre off is another" (nql (mc-at +double_0) (mc-at (/ +double_1 (const (n2d 1000))))))

;a square of four round its middle, and with one of them out: two edges
;have an end inside its border and nothing over them
(defq mc_fan '(((0 0 0) (0 0 2) (1 0 1)) ((0 0 2) (2 0 2) (1 0 1)) ((2 0 2) (2 0 0) (1 0 1)) ((2 0 0) (0 0 0) (1 0 1)))
	mc_gap (mc-mesh (rest mc_fan)))
(defun mc-inside (verts &optional hole) (mesh-open-inside verts +mc_stride +double_0 +double_0 +double_2 +double_2 hole))
(assert-eq "a square's border is not open inside it" 0 (mc-inside (mc-mesh mc_fan)))
(assert-eq "a triangle out of it is" 2 (mc-inside mc_gap))
(assert-eq "but not where the surface has a hole" 0 (mc-inside mc_gap (lambda (a b) :t)))

;two in the one plane, one over the other, of two kinds
(defun mc-pair (tri n kind) (mesh-fights (cat mc_tri (mc-mesh (list tri) n kind)) +mc_stride +mc_kind))
(assert-eq "two kinds in one place fight" 1 (mc-pair mc_one +mc_up 1))
(assert-eq "of the one kind they do not" 0 (mc-pair mc_one +mc_up 0))
(assert-eq "nor facing the other way" 0 (mc-pair (reverse mc_one) +mc_down 1))
(assert-eq "nor a metre over it" 0 (mc-pair '((0 1 0) (0 1 2) (2 1 0)) +mc_up 1))
(assert-eq "nor beside it" 0 (mc-pair '((5 0 0) (5 0 2) (7 0 0)) +mc_up 1))
