;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Levels of detail that morph: each corner of a mesh given the nearest place
; to it of a coarser mesh of the same thing, and the normal there, so a
; vertex shader brings the finer to the coarser's shape as it nears where
; the coarser takes its place, and none pops as they change places.
;
; A mesh is its corners as the shaders want them, seven floats each, x y z
; w and the normal, three a triangle, (mesh-corners-smooth). The coarser's
; triangles are put in a grid of cells by their middles, and the nearest
; place to a corner is looked for in rings of cells round its own, out
; till no triangle further off could be nearer, in VP, lib/mesh/lisp.vp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")

;the nearest place of a mesh to each vertex, in VP, lib/mesh/lisp.vp
(ffi (path-to-absolute "./mesh_nearest") mesh-nearest)

;module
(env-push)

;the most cells a grid has each way, and the least size of one
(defq +morph_cells 64 +morph_least (/ +double_1 (n2d 1000000)))

(defun mesh-grid (corners)
	; (mesh-grid corners) -> (starts order place dims)
	;the triangles of a mesh's corners in a grid of cells, each in the cell
	;its middle is in: a cell twice as big as the furthest a triangle
	;reaches from its middle, or as big as it must be for no more than
	;+morph_cells each way. order the triangles cell by cell, starts each
	;cell's first of them and one more, place the grid's corner, a cell's
	;size and that reach, dims how many cells each way, x first
	(defq d (nums-convert corners (doubles)) tris (/ (length d) 21) reach +double_0
		mids (map! (lambda ()
				(defq at (* (!) 21) a (slice d at (+ at 3)) b (slice d (+ at 7) (+ at 10))
					c (slice d (+ at 14) (+ at 17)) mid (nums-scale (nums-add (nums-add a b) c) +double_1/3))
				(each (lambda (p)
						(defq v (nums-sub p mid))
						(setq reach (max reach (nums-dot v v))))
					(list a b c))
				mid)
			'() 0 tris))
	;the other tasks of the node given a turn between each part, (task-slice)
	(task-slice)
	(defq lo (reduce (lambda (lo p) (nums-min lo p lo)) mids (cat (first mids)))
		hi (reduce (lambda (hi p) (nums-max hi p hi)) mids (cat (first mids)))
		reach (sqrt reach) span (nums-sub hi lo)
		cell (max (* reach +double_2) (/ (reduce (const max) span +double_0) (n2d (dec +morph_cells)))
			+morph_least)
		dims (map (# (inc (n2i (/ %0 cell)))) span)
		keys (map (lambda (mid)
				(bind '(ix iy iz) (map (lambda (v n) (min (dec n) (n2i (/ v cell)))) (nums-sub mid lo) dims))
				(+ ix (* (first dims) (+ iy (* (second dims) iz)))))
			mids)
		cells (apply (const *) dims) counts (fill (nums) cells 0) order (fill (nums) tris 0))
	(task-slice)
	;how many in each cell, then where each cell starts, then each put
	(each (# (elem-set counts %0 (inc (elem-get counts %0)))) keys)
	(defq starts (reduce (# (push %0 (+ (last %0) %1))) counts (nums 0)) put (slice starts 0 cells))
	(each (lambda (key)
			(elem-set order (elem-get put key) (!))
			(elem-set put key (inc (elem-get put key))))
		keys)
	(bind '(ox oy oz) lo)
	(list starts order (floats (n2f ox) (n2f oy) (n2f oz) (n2f cell) (n2f reach)) (apply (const nums) dims)))

(defun mesh-morph (fine coarse &optional stride normal_at)
	; (mesh-morph fine coarse [stride normal_at]) -> floats
	;a mesh's corners, seven floats each, x y z w and the normal, each
	;followed by the nearest place to it of the surface of coarse's, a
	;coarser mesh of the same thing, and the normal there, thirteen; coarse
	;:nil, the coarsest, each its own place and normal again. Corners of
	;an app's own layout, stride floats each, its place the first three
	;and its normal the three at normal_at, are followed so too, six more
	;each, whatever else a corner carries left as it is: a car's, x y z,
	;its normal and its part, is 7 and 3
	(setd stride 7 normal_at 4)
	(defq out (floats))
	(each! (lambda ()
			(defq c (slice fine (defq at (* (!) stride)) (+ at stride)))
			(push out c (slice c 0 3) (slice c normal_at (+ normal_at 3))))
		'() 0 (/ (length fine) stride))
	;the other tasks of the node given a turn between each part, (task-slice):
	;a fine stone is 60,000 corners, and a farm's child making one may be
	;on a desktop's node
	(task-slice)
	(when coarse
		;the coarser mesh's corners as the grid wants them, x y z w and the
		;normal, of one of another layout
		(unless (and (= stride 7) (= normal_at 4))
			(defq corners (floats) w (floats +float_1))
			(each! (lambda ()
					(defq at (* (!) stride))
					(push corners (slice coarse at (+ at 3)) w (slice coarse (+ at normal_at) (+ at normal_at 3))))
				'() 0 (/ (length coarse) stride))
			(setq coarse corners))
		(bind '(starts order place dims) (mesh-grid coarse))
		(task-slice)
		(mesh-nearest out (+ stride 6) stride coarse starts order place dims))
	out)

;module
(export-symbols '(mesh-morph mesh-grid mesh-nearest))
(env-pop)
