;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The surface of a field written in the shader language, a mesh of it.
;
; A field is a file of the shader language, lib/gpu/shader.inc, that has a
; function (defun field :float (:vec3 p) ...), a near distance to a
; surface, less than 0 inside it, with what inputs and buffers it reads
; of its own, the numbers of a shape. It is made a kernel here, run over
; a whole grid of places in one call of native code, lib/gpu/vp.inc, on
; the CPU, never the GPU: the same code on every node of a machine, so a
; place has the one value whichever task asks and whenever, and two grids
; that share a face have the same numbers on it. A place is so many whole
; steps from 0, worked out as the one product each way, never an origin
; and a sum, so a place two grids share is the one sum in both.
;
; Which of its corners are inside is worked out for every cube by a
; second kernel, and only the cubes the surface goes through are marched,
; by the tables of surface.inc. A vertex is where the surface cuts an
; edge of a cube; its normal the slope of the field there, of the grid,
; one place more all round, so nothing is welded and two grids meet with
; no seam; or flat, each triangle's own.
;
; The random numbers of a shape are made by Lisp, (iso-picks) of a seed,
; and given to the field as its inputs and buffers; the noise of a place
; is lib/gpu/shaders/noise.shader's, a function of the place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././gpu/vp.inc")
(import "./surface.inc")

;module
(env-push)

;the corners of a cube in the order the tables have them, 0 to 3 round
;the near face, 4 to 7 round the far, and the two corners of each edge;
;the kernel a field is made, its text after the field's own, and the
;kernel of the cases, which every field shares
(defq +field_corners ''((0 0 0) (1 0 0) (1 1 0) (0 1 0) (0 0 1) (1 0 1) (1 1 1) (0 1 1))
	+field_edges ''((0 1) (1 2) (2 3) (3 0) (4 5) (5 6) (6 7) (7 4) (0 4) (1 5) (2 6) (3 7))
	+field_grid_text (cat
		"\n(defbuffer field_grid :float :write)\n"
		"(definput :int field_x 0)\n(definput :int field_y 0)\n(definput :int field_z 0)\n"
		"(definput :int field_stride 1)\n(definput :int field_side 8)\n(definput :float field_step 1.0)\n"
		"(defun main :void (:int i)\n"
		"	(defq z (/ i (* field_side field_side)) rest (- i (* z field_side field_side))\n"
		"		y (/ rest field_side) x (- rest (* y field_side)))\n"
		"	(elem-set field_grid i (field (* (vec3 (float (+ field_x (* x field_stride)))\n"
		"		(float (+ field_y (* y field_stride))) (float (+ field_z (* z field_stride)))) field_step))))\n")
	+field_cases_text (cat
		"(defbuffer field_grid :float :read)\n(defbuffer field_cases :int :write)\n"
		"(definput :int field_side 8)\n(definput :int field_cubes 5)\n"
		"(defun solid :int (:int x y z)\n"
		"	(if (<= (elem-get field_grid (+ x (* field_side (+ y (* field_side z))))) 0.0) 1 0))\n"
		"(defun main :void (:int i)\n"
		"	(defq z (/ i (* field_cubes field_cubes)) rest (- i (* z field_cubes field_cubes))\n"
		"		y (/ rest field_cubes) x (- rest (* y field_cubes))\n"
		"		x0 (+ x 1) y0 (+ y 1) z0 (+ z 1) x1 (+ x 2) y1 (+ y 2) z1 (+ z 2))\n"
		"	(elem-set field_cases i (logior (solid x0 y0 z0) (<< (solid x1 y0 z0) 1) (<< (solid x1 y1 z0) 2)\n"
		"		(<< (solid x0 y1 z0) 3) (<< (solid x0 y0 z1) 4) (<< (solid x1 y0 z1) 5)\n"
		"		(<< (solid x1 y1 z1) 6) (<< (solid x0 y1 z1) 7))))\n"))

(defun field-cases ()
	; (field-cases) -> (program native)
	;the kernel of the cases, made the once by a task
	(defq text +field_cases_text)
	(memoize :field_cases (progn
		(defq program (shader-from-text text))
		(list program (shader-vp-kernel program))) 1))

(defun field-load (file)
	; (field-load file) -> field
	;a field of a file of the shader language, and what it imports, made
	;the kernel of a grid of it: its native code assembled the first time
	;this CPU meets it, and kept. The once a file by a task
	(defq text +field_grid_text)
	(memoize (sym file) (progn
		(defq program (shader-from-text (cat (shader-text file) text)))
		(list program (shader-vp-kernel program))) 11))

(defun field-grid (field x y z stride step side &optional vals bufs)
	; (field-grid field x y z stride step side [vals bufs]) -> floats
	;the field's value at each place of a grid, side of them each way, x
	;fastest, then y, then z: the first at x y z, whole numbers, each
	;stride on from the last, a place those times step. vals the field's
	;inputs, ((name val) ...), bufs its buffers, a floats or a str each,
	;in the order it has them
	(bind '(program native) field)
	(defq n (* side side side) grid (fill (floats) n +float_0))
	(shader-vp-run program native (shader-vp-frame program native (cat (list
			(list 'field_x x) (list 'field_y y) (list 'field_z z) (list 'field_stride stride)
			(list 'field_side side) (list 'field_step step)) (ifn vals '())))
		0 n (cat (ifn bufs '()) (list grid)))
	grid)

(defun field-slope (grid g side s2)
	; (field-slope grid g side s2) -> doubles
	;the slope of the field at a place of the grid, of its neighbours
	(doubles (n2d (- (elem-get grid (inc g)) (elem-get grid (dec g))))
		(n2d (- (elem-get grid (+ g side)) (elem-get grid (- g side))))
		(n2d (- (elem-get grid (+ g s2)) (elem-get grid (- g s2))))))

(defun field-march (grid side x y z stride step &optional flat)
	; (field-march grid side x y z stride step [flat]) -> floats
	;the surface through a grid, (field-grid) of the same numbers, where
	;its field is 0: its triangles, each corner x y z 1 and its normal,
	;seven floats, as the shaders want them. The cubes marched are those
	;of the grid but for the one all round, kept for the slopes; flat,
	;each triangle's own normal at its three corners
	(bind '(cases_prog cases_native) (field-cases))
	(defq marched (- side 3) nc (* marched marched marched) s2 (* side side)
		cases (str-alloc (* nc 4))
		offs (map (lambda ((cx cy cz)) (+ cx (* side cy) (* s2 cz))) +field_corners)
		at (map (lambda ((cx cy cz)) (list (n2d cx) (n2d cy) (n2d cz))) +field_corners)
		out (list (doubles)) tri_seqs (list +tri_edges) sk (* (n2d stride) step)
		bx (* (n2d (+ x stride)) step) by (* (n2d (+ y stride)) step) bz (* (n2d (+ z stride)) step))
	(shader-vp-run cases_prog cases_native (shader-vp-frame cases_prog cases_native (list
			(list 'field_side side) (list 'field_cubes marched))) 0 nc (list grid cases))
	(each! (lambda ()
			(defq c (get-uint cases (* (!) 4)))
			(when (< 0 c 255)
				;the cube's place among those marched, its first corner in the
				;grid one in from the edge each way
				(defq i (!) cz (/ i (* marched marched)) rest (- i (* cz marched marched)) cy (/ rest marched)
					cx (- rest (* cy marched)) base (+ (inc cx) (* side (inc cy)) (* s2 (inc cz)))
					fx (n2d cx) fy (n2d cy) fz (n2d cz)
					verts (list :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil))
				;the triangles of the case, three edges each of its span of them
				(defq te (elem-get +tri_start c) te_end (elem-get +tri_start (inc c)))
				(while (< te te_end)
					;the vertex of each edge, the once a cube
					(each! (lambda (e)
							(unless (elem-get verts e)
								(bind '(a b) (elem-get +field_edges e))
								(defq ga (+ base (elem-get offs a)) gb (+ base (elem-get offs b))
									va (n2d (elem-get grid ga)) vb (n2d (elem-get grid gb))
									t (/ va (- va vb)))
								(bind '((ax ay az) (ex ey ez)) (list (elem-get at a) (elem-get at b)))
								(defq p (doubles (+ bx (* sk (+ fx ax (* (- ex ax) t))))
									(+ by (* sk (+ fy ay (* (- ey ay) t))))
									(+ bz (* sk (+ fz az (* (- ez az) t)))) +double_1))
								(elem-set verts e (if flat p
									(cat p (vec-unit (vec-lerp (field-slope grid ga side s2) (field-slope grid gb side s2) t)
										(const (doubles +double_0 +double_1 +double_0))))))))
						tri_seqs te (+ te 3))
					(defq v0 (elem-get verts (elem-get +tri_edges te)) v1 (elem-get verts (elem-get +tri_edges (+ te 2)))
						v2 (elem-get verts (elem-get +tri_edges (inc te))))
					(cond
						(flat (defq n (vec-face-normal (slice v0 0 3) (slice v1 0 3) (slice v2 0 3) +doubles_zero3))
							(push out v0 n v1 n v2 n))
						((push out v0 v1 v2)))
					(setq te (+ te 3)))))
		'() 0 nc)
	(nums-convert (apply (const cat) out) (floats)))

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

;module
(export-symbols '(field-load field-grid field-march field-corners))
(env-pop)
