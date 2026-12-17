;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The surface of a field written in the shader language, a mesh of it.
;
; A field is a file of the shader language, lib/gpu/shader.inc, that has a
; function (defun field :float (:vec3 p) ...), a near distance to a
; surface, less than 0 inside it, with what inputs and buffers it reads
; of its own, the numbers of a shape. It is made a kernel here, run over
; a whole grid of places at once: on the GPU of the node, lib/gpu/kernel.inc,
; and on a machine with none on the CPU, native code, lib/gpu/vp.inc, never
; some of each. A GPU's sums are its own, quick, and differ from the CPU's
; in the last places of a float, but the one GPU gives the one numbers
; every time: a place has the one value whichever task asks and whenever,
; and two grids that share a face have the same numbers on it,
; tests/gpu/test_field_gpu.lisp. A place is so many whole steps from 0,
; worked out as the one product each way, never an origin and a sum, so a
; place two grids share is the one sum in both.
;
; The cubes the surface goes through, those whose corners are not all
; inside nor all out, are marched by the tables of surface.inc, in VP,
; lib/mesh/lisp.vp. A vertex is where the surface cuts an edge of a cube;
; its normal the slope of the field there, of the grid, one place more
; all round, so nothing is welded and two grids meet with no seam; or
; flat, each triangle's own.
;
; The random numbers of a shape are made by Lisp, (iso-picks) of a seed,
; and given to the field as its inputs and buffers; the noise of a place
; is lib/gpu/shaders/noise.shader's, a function of the place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././gpu/vp.inc")
(import "././gpu/kernel.inc")
(import "./surface.inc")

;module
(env-push)

;the surface through a grid, lib/mesh/lisp.vp
(ffi (path-to-absolute "./field_march") field-march-cubes)
; (field-march-cubes grid side bx by bz sk flat starts edges) -> floats

;the kernel a field is made, its text after the field's own; and the
;tables of the march, each case's first of its triangles' edges and one
;more, and the three edges of each, surface.inc's, as the native takes
;them
(defq +field_grid_text (cat
		"\n(defbuffer field_grid :float :write)\n"
		"(definput :int field_x 0)\n(definput :int field_y 0)\n(definput :int field_z 0)\n"
		"(definput :int field_stride 1)\n(definput :int field_side 8)\n(definput :float field_step 1.0)\n"
		"(defun main :void (:int i)\n"
		"	(defq z (/ i (* field_side field_side)) rest (- i (* z field_side field_side))\n"
		"		y (/ rest field_side) x (- rest (* y field_side)))\n"
		"	(elem-set field_grid i (field (* (vec3 (float (+ field_x (* x field_stride)))\n"
		"		(float (+ field_y (* y field_stride))) (float (+ field_z (* z field_stride)))) field_step))))\n")
	+field_starts (apply (const nums) (map (const identity) +tri_start))
	+field_edges (apply (const nums) (map (const identity) +tri_edges)))

(defun field-load (file)
	; (field-load file) -> field
	;a field of a file of the shader language, and what it imports, made
	;the kernel of a grid of it: its native code assembled the first time
	;this CPU meets it, and kept, and the kernel for the GPU of the node if
	;it has one and the machine's GPU builds it in a while, else its grids
	;are run on the CPU, (shader-gpu-kernel-tried). The once a file by a task
	(defq text +field_grid_text)
	(memoize (sym file) (progn
		(defq program (shader-from-text (cat (shader-text file) text)))
		(list program (shader-vp-kernel program) (shader-gpu-kernel-tried program))) 11))

(defun field-grid (field x y z stride step side &optional vals bufs)
	; (field-grid field x y z stride step side [vals bufs]) -> floats
	;the field's value at each place of a grid, side of them each way, x
	;fastest, then y, then z: the first at x y z, whole numbers, each
	;stride on from the last, a place those times step. vals the field's
	;inputs, ((name val) ...), bufs its buffers, a floats or a str each,
	;in the order it has them
;on the GPU of the node, or with none on the CPU a row of the grid at
	;a time, the node's other tasks given a turn between, (shader-run)
	(bind '(program native kernel) field)
	(defq n (* side side side) grid (fill (floats) n +float_0))
	(shader-run program native kernel
		(cat (list (list 'field_x x) (list 'field_y y) (list 'field_z z) (list 'field_stride stride)
			(list 'field_side side) (list 'field_step step)) (ifn vals '()))
		0 n (cat (ifn bufs '()) (list grid)) side)
	grid)

(defun field-march (grid side x y z stride step &optional flat)
	; (field-march grid side x y z stride step [flat]) -> floats
	;the surface through a grid, (field-grid) of the same numbers, where
	;its field is 0: its triangles, each corner x y z 1 and its normal,
	;seven floats, as the shaders want them. The cubes marched are those
	;of the grid but for the one all round, kept for the slopes; flat,
	;each triangle's own normal at its three corners. In VP
	(field-march-cubes grid side (* (n2d (+ x stride)) step) (* (n2d (+ y stride)) step) (* (n2d (+ z stride)) step)
		(* (n2d stride) step) flat +field_starts +field_edges))

(defun field-corners (field size &optional vals bufs flat)
	; (field-corners field size [vals bufs flat]) -> floats
	;the mesh of a shape, a field in the cube -1 to 1, at size samples
	;each way, as (Iso-field size) has them: its corners, x y z 1 and the
	;normal, as (mesh-corners-smooth) gives those of a (Mesh-iso), or
	;flat, as (mesh-corners). A sample is an odd number of steps of one
	;over size from the middle, a grid of two more each way round it for
	;the slopes
	(defq side (+ size 2) x (neg (inc size)) step (recip (n2d size)))
	(field-march (field-grid field x x x 2 step side vals bufs) side x x x 2 step flat))

(defun mainland-root (up i)
	; (mainland-root up i) -> num
	;the island place i is of, the place its links up end at, each link it
	;passes made to skip the next on the way, so the next look is shorter
	(while (/= (elem-get up i) i)
		(elem-set up i (elem-get up (elem-get up i)))
		(setq i (elem-get up i)))
	i)

(defun mesh-islands (corners &optional stride)
	; (mesh-islands corners [stride]) -> (floats ...)
	;a mesh's corners, (field-corners), as its islands, each the triangles
	;that share corners: one that touches the rest at no corner is an
	;island of its own. A corner is the one place by its bits, as the march
	;makes one two triangles share; stride the floats of a corner, its
	;place the first three, 7 if not said. The corners as they were, the
	;one island, if they are all the one
	(setd stride 7)
	(defq bytes (* (length corners) 4) raw (obj-set (str-alloc bytes) +str_data bytes corners)
		span (* stride 4) places (Fmap 4093) ids (nums) up (nums) tris (/ (length corners) (* stride 3)))
	;each corner's place a number, from 0, each its own island to start
	(each! (lambda ()
			(defq at (* (!) span) key (slice raw at (+ at 12)))
			(unless (defq id (. places :find key))
				(. places :insert key (setq id (length up)))
				(push up id))
			(push ids id))
		'() 0 (* tris 3))
	;the islands of each triangle's corners made the one
	(each! (lambda ()
			(defq at (* (!) 3) a (mainland-root up (elem-get ids at)))
			(elem-set up (mainland-root up (elem-get ids (inc at))) a)
			(elem-set up (mainland-root up (elem-get ids (+ at 2))) a))
		'() 0 tris)
	;the one island as it is, else each triangle put with its island's
	(defq first_root (mainland-root up (first ids)))
	(if (some! (lambda () (= (mainland-root up (elem-get ids (* (!) 3))) first_root)) '() :t 0 tris)
		(list corners)
		(defq slots (fill (nums) (length up) -1) islands (list))
		(each! (lambda ()
				(defq r (mainland-root up (elem-get ids (* (!) 3))) at (* (!) 3 stride))
				(when (< (elem-get slots r) 0)
					(elem-set slots r (length islands))
					(push islands (floats)))
				(push (elem-get islands (elem-get slots r)) (slice corners at (+ at (* 3 stride)))))
			'() 0 tris)
		islands))

(defun mesh-mainland (corners &optional stride)
	; (mesh-mainland corners [stride]) -> floats
	;a mesh's corners with only its biggest island kept, (mesh-islands),
	;sorted by size: every other is dropped, whatever its size
	(first (sort (mesh-islands corners stride) (lambda (a b) (- (length b) (length a))))))

;module
(export-symbols '(field-load field-grid field-march field-corners field-march-cubes mesh-islands mesh-mainland))
(env-pop)
