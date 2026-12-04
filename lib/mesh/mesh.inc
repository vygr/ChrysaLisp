;;;;;;;;;;
; tri mesh
;;;;;;;;;;

(import "./surface.inc")
(import "./obj.inc")

;module
(env-push)

(enums +tri 0
	(enum i0 i1 i2 in))

(defmacro Tri (i0 i1 i2 in)
	`(nums ,i0 ,i1 ,i2 ,in))

;a face goes round counter clockwise as it is seen from outside, and its
;normal points out, the way it is done everywhere, and what a shader and
;the triangle pipeline of lib/gpu/ take. Each of the makers below gives its
;faces so, and a mesh that is loaded is taken to be so.

(defmacro Normal (p0 p1 p2)
	;a triangle with no area adds nothing to a smooth normal; of the class
	;of its corners, doubles or floats
	`(vector-face-normal ,p0 ,p1 ,p2 (if (floats?? ,p0) +floats_zero3 +doubles_zero3)))

(defun mesh-singles (v)
	; (mesh-singles v) -> floats
	;what a mesh holds, its vertices and normals, singles, as the shaders
	;take them: worked out as doubles, made floats the once as it is made
	(nums-convert v (floats)))

;what a vector of a mesh is rounded to, to find its like
(defq +mesh_quant (n2d 0.0001))

(defun opt-vector (vector part)
	; (opt-vector vector part) -> (new_vector new_indices)
	;of the class of vector, a vector rounded as a doubles, quant is of them
	(defq vec_map (Fmap 101) vec_imap (nums) new_vecs (slice vector 0 0) idx -1)
	(each (#
			(defq q (vector-quant (nums-convert %0 (doubles)) +mesh_quant))
			(unless (defq i (. vec_map :find q))
				(. vec_map :insert q (setq idx (inc idx) i idx))
				(push new_vecs (nums-convert q (slice vector 0 0))))
			(push vec_imap i)) (partition vector part))
	(list new_vecs vec_imap))

(defun opt-mesh (verts norms tris)
	; (opt-mesh verts norms tris) -> (new_verts new_norms new_tris)
	(bind '(new_verts vert_map) (opt-vector verts +vec4_size))
	(bind '(new_norms norm_map) (opt-vector norms +vec3_size))
	(defq new_tris (reduce (lambda (%0 (i0 i1 i2 in))
				(push %0
					(elem-get vert_map i0)
					(elem-get vert_map i1)
					(elem-get vert_map i2)
					(elem-get norm_map in)))
			(partition tris +tri_size) (cap (length tris) (nums))))
	(list new_verts new_norms new_tris))

(defun gen-norms (verts tris)
	; (gen-norms verts tris) -> (norms new_tris)
	(cap (length tris) (defq norms (slice verts 0 0)) (defq new_tris (nums)))
	(each (lambda ((i0 i1 i2 &ignore))
			(push new_tris i0 i1 i2 (/ (length norms) +vec3_size))
			(setq i0 (* i0 +vec4_size) i1 (* i1 +vec4_size) i2 (* i2 +vec4_size))
			(push norms (Normal
					(slice verts i0 (+ i0 +vec3_size))
					(slice verts i1 (+ i1 +vec3_size))
					(slice verts i2 (+ i2 +vec3_size)))))
		(partition tris +tri_size))
	(list norms new_tris))

(defclass Mesh () :nil
	; (Mesh) -> mesh
	(def this :verts (floats) :norms (floats) :tris (nums))

	(defgetmethod :verts)
	(defgetmethod :norms)
	(defgetmethod :tris)

	(defmethod :normals ()
		; (. mesh :normals) -> mesh
		(raise :verts :tris)
		(bind '(norms tris) (gen-norms verts tris))
		(lower :norms :tris))

	(defmethod :optimise ()
		; (. mesh :optimise) -> mesh
		(raise :verts :norms :tris)
		(bind '(verts norms tris) (opt-mesh verts norms tris))
		(lower :verts :norms :tris)))

(defclass Mesh-sphere (radius eps) (Mesh)
	; (Mesh-sphere radius eps) -> mesh
	(defq eps2 (* eps 2) eps2_r (n2d eps2)
		step (/ +double_2pi eps2_r)
		verts (doubles) norms (doubles) tris (nums)
		;pre-calculate longitudinal (horizontal) angles
		;prevents recalculating the same sines and cosines for every latitude ring
		x_sins (map! (# (sin (* (n2d (!)) step))) '() 0 eps2)
		x_coses (map! (# (cos (* (n2d (!)) step))) '() 0 eps2))
	; gen verts
	(for 1 eps
		(task-slice)
		(defq ya (* (n2d (!)) step) yv (* radius (cos ya)) r (* radius (sin ya)))
		(each! (# (push verts (* r %0) yv (* r %1) +double_1)) (list x_sins x_coses)))
	(push verts +double_0 radius +double_0 +double_1 +double_0 (neg radius) +double_0 +double_1)
	; gen norms and tris for mid section strips
	(for 1 (dec eps)
		(task-slice)
		; Hoist Y-based index out of the inner loop
		(defq y_eps2 (* (dec (!)) eps2))
		(for 0 eps2
			(defq xn (% (inc (!)) eps2)
				i0 (+ (!) y_eps2) i1 (+ xn y_eps2)
				i2 (+ i0 eps2) i3 (+ i1 eps2)
				in (/ (length norms) +vec3_size))
			(push tris i0 i2 i1 in i2 i3 i1 in)
			; Scale indices to byte offsets for normal generation
			(setq i0 (* i0 +vec4_size) i1 (* i1 +vec4_size) i2 (* i2 +vec4_size))
			(push norms (Normal
					(slice verts i0 (+ i0 +vec3_size))
					(slice verts i2 (+ i2 +vec3_size))
					(slice verts i1 (+ i1 +vec3_size))))))
	; gen norms and tris for end cap fans
	(defq y (* eps2 (- eps 2)))
	(for 0 eps2
		(defq xn (% (inc (!)) eps2)
			i0 (+ (!) y) i1 (+ xn y)
			i2 (dec (/ (length verts) +vec4_size))
			in (/ (length norms) +vec3_size))
		(push tris i0 i2 i1 in)
		(setq i0 (* i0 +vec4_size) i1 (* i1 +vec4_size) i2 (* i2 +vec4_size))
		(push norms (Normal
				(slice verts i0 (+ i0 +vec3_size))
				(slice verts i2 (+ i2 +vec3_size))
				(slice verts i1 (+ i1 +vec3_size))))
		(defq i0 xn i1 (!)
			i2 (- (/ (length verts) +vec4_size) 2)
			in (/ (length norms) +vec3_size))
		(push tris i0 i2 i1 in)
		(setq i0 (* i0 +vec4_size) i1 (* i1 +vec4_size) i2 (* i2 +vec4_size))
		(push norms (Normal
				(slice verts i0 (+ i0 +vec3_size))
				(slice verts i2 (+ i2 +vec3_size))
				(slice verts i1 (+ i1 +vec3_size)))))
	(setq verts (mesh-singles verts) norms (mesh-singles norms))
	(lower :verts :norms :tris))

(defclass Mesh-cylinder (radius height eps) (Mesh)
	; (Mesh-cylinder radius height eps) -> mesh
	;a cylinder that stands on the y axis, its middle at the origin, eps
	;sides round, with its two ends closed
	(defq step (/ +double_2pi (n2d eps)) half (* height +double_1/2)
		verts (doubles) tris (nums)
		xs (map! (# (* radius (sin (* (n2d (!)) step)))) '() 0 eps)
		zs (map! (# (* radius (cos (* (n2d (!)) step)))) '() 0 eps))
	;a ring at the top, a ring at the bottom, then the middle of each end
	(each! (# (push verts %0 half %1 +double_1)) (list xs zs))
	(each! (# (push verts %0 (neg half) %1 +double_1)) (list xs zs))
	(push verts +double_0 half +double_0 +double_1 +double_0 (neg half) +double_0 +double_1)
	(for 0 eps
		(defq t0 (!) t1 (% (inc (!)) eps) b0 (+ t0 eps) b1 (+ t1 eps))
		;the side, two faces, then a slice of each end
		(push tris t0 b0 t1 0 b0 b1 t1 0
			(* eps 2) t0 t1 0 (inc (* eps 2)) b1 b0 0))
	(bind '(norms tris) (gen-norms verts tris))
	(setq verts (mesh-singles verts) norms (mesh-singles norms))
	(lower :verts :norms :tris))

(defclass Mesh-torus (radius_ring radius_body eps) (Mesh)
	; (Mesh-torus radius_ring radius_body eps) -> mesh
	(defq eps2 (* eps 2) eps_r (n2d eps) eps2_r (n2d eps2)
		y_step (/ +double_2pi eps_r) x_step (/ +double_2pi eps2_r)
		verts (doubles) norms (doubles) tris (nums)
		;pre-calculate toroidal (horizontal) angles
		;prevents recalculating the same sines and cosines for every single ring
		x_sins (map! (# (sin (* (n2d (!)) x_step))) '() 0 eps2)
		x_coses (map! (# (cos (* (n2d (!)) x_step))) '() 0 eps2))
	; gen verts
	(for 0 eps
		(task-slice)
		(defq ya (* (n2d (!)) y_step) yv (* radius_body (cos ya))
			r (+ radius_ring (* radius_body (sin ya))))
		(each! (# (push verts (* r %0) yv (* r %1) +double_1)) (list x_sins x_coses)))
	; gen norms and tris
	(for 0 eps
		(task-slice)
		; Hoist the Y-based index calculations out of the inner X loop
		(defq y_eps2 (* (!) eps2) yn_eps2 (* (% (inc (!)) eps) eps2))
		(for 0 eps2
			(defq xn (% (inc (!)) eps2)
				i0 (+ (!) y_eps2) i1 (+ xn y_eps2)
				i2 (+ (!) yn_eps2) i3 (+ xn yn_eps2)
				in (/ (length norms) +vec3_size))
			(push tris i2 i1 i0 in i2 i3 i1 in)
			; Scale indices to byte offsets for the normal generation
			(setq i0 (* i0 +vec4_size) i1 (* i1 +vec4_size) i2 (* i2 +vec4_size))
			(push norms (Normal
					(slice verts i0 (+ i0 +vec3_size))
					(slice verts i2 (+ i2 +vec3_size))
					(slice verts i1 (+ i1 +vec3_size))))))
	(setq verts (mesh-singles verts) norms (mesh-singles norms))
	(lower :verts :norms :tris))

;evaluates a single 2D slice of the 3D volume
(defun eval-slice (z)
	(defq slc (cap (* gw gh 2) (list)) pz (elem-get z_points z))
	(each (lambda (py) (defq y (!))
			(each (lambda (px) (defq x (!))
					(push slc (Vec3-d px py pz) (get_scalar_fnc iso :get_scalar x y z)))
				x_points))
		y_points)
	slc)

(defclass Mesh-iso (iso isolevel) (Mesh)
	; (Mesh-iso iso isolevel) -> mesh
	(bind '(gw gh gd) (. iso :get_metrics))
	(bind '(cx cy cz) (get :center iso))
	(bind '(sx sy sz) (get :scale iso))
	(defq verts (doubles) norms (doubles) tris (nums)
		cw (dec gw) ch (dec gh) cd (dec gd)
		get_scalar_fnc (.? iso :get_scalar)
		;precalculate axes coordinates to avoid vector math in the inner loops
		x_points (map! (# (* (- (n2d (!)) cx) sx)) '() 0 gw)
		y_points (map! (# (* (- (n2d (!)) cy) sy)) '() 0 gh)
		z_points (map! (# (* (- (n2d (!)) cz) sz)) '() 0 gd))
	; march through the Z depth, on slice at a time
	(defq slice_z :nil slice_z1 (eval-slice 0))
	(for 0 cd
		(setq slice_z slice_z1 slice_z1 (eval-slice (inc (!))))
		(for 0 ch
			(task-slice)
			(defq y (!) i_y0 (* y gw 2) i_y1 (* (inc y) gw 2))
			(for 0 cw
				(defq x (!) ix (* x 2)
					ix1 (* (inc x) 2)
					idx_00 (+ i_y0 ix)
					idx_10 (+ i_y0 ix1)
					idx_01 (+ i_y1 ix)
					idx_11 (+ i_y1 ix1))
				; Extract cached 3D coordinates and scalar values for the 8 corners
				(each (lambda ((v0 v1 v2))
						(defq i (/ (length verts) +vec4_size) in (/ (length norms) +vec3_size))
						(push tris i (+ i 2) (inc i) in)
						(push verts v0 +double_1 v1 +double_1 v2 +double_1)
						(push norms (Normal v0 v2 v1)))
					(iso-surface (list
							(elem-get slice_z1 idx_00)
							(elem-get slice_z1 idx_10)
							(elem-get slice_z idx_10)
							(elem-get slice_z idx_00)
							(elem-get slice_z1 idx_01)
							(elem-get slice_z1 idx_11)
							(elem-get slice_z idx_11)
							(elem-get slice_z idx_01)
							(elem-get slice_z1 (inc idx_00))
							(elem-get slice_z1 (inc idx_10))
							(elem-get slice_z (inc idx_10))
							(elem-get slice_z (inc idx_00))
							(elem-get slice_z1 (inc idx_01))
							(elem-get slice_z1 (inc idx_11))
							(elem-get slice_z (inc idx_11))
							(elem-get slice_z (inc idx_01))) isolevel)))))
	(bind '(verts norms tris) (opt-mesh verts norms tris))
	(setq verts (mesh-singles verts) norms (mesh-singles norms))
	(lower :verts :norms :tris))

(defclass Mesh-data (num_verts num_norms num_tris data) (Mesh)
	; (Mesh-data num_verts num_norms num_tris data) -> mesh
	(lower
		(:verts (push (floats) (slice data (defq i 0) (++ i (* num_verts (const (* +int_size +vec4_size)))))))
		(:norms (push (floats) (slice data i (++ i (* num_norms (const (* +int_size +vec3_size)))))))
		(:tris (push (nums) (slice data i (++ i (* num_tris (const (* +long_size +tri_size)))))))))

(defclass Mesh-obj (stream) (Mesh)
	; (Mesh-obj stream) -> mesh
	;the positions and faces of an .obj, (obj-read), in a ball of radius 1,
	;its normals worked out from its faces
	(defq obj (obj-read stream) positions (. obj :find :positions) verts (doubles) tris (nums))
	(each! (# (push verts (elem-get positions (* (!) 3)) (elem-get positions (inc (* (!) 3)))
				(elem-get positions (+ (* (!) 3) 2)) +double_1)) '() 0 (/ (length positions) 3))
	;a corner is three numbers, a triangle nine, the first of each corner
	;its position
	(each (lambda ((material corners))
			;a triangle is nine numbers
			(each! (lambda () (defq at (* (!) 9))
					(push tris (elem-get corners at) (elem-get corners (+ at 3)) (elem-get corners (+ at 6)) 0))
				'() 0 (/ (length corners) 9)))
		(. obj :find :groups))
	(bind '((cx cy cz) scale) (vector-bounds-sphere verts +vec4_size))
	(defq scale (if (> scale +double_0) (recip scale) +double_1)
		matrix (doubles
			scale +double_0 +double_0 (* scale (neg cx))
			+double_0 scale +double_0 (* scale (neg cy))
			+double_0 +double_0 scale (* scale (neg cz))
			+double_0 +double_0 +double_0 +double_1))
	(bind '(norms tris) (gen-norms (mat4x4-vec4-mul matrix verts verts) tris))
	(bind '(verts norms tris) (opt-mesh verts norms tris))
	(setq verts (mesh-singles verts) norms (mesh-singles norms))
	(lower :verts :norms :tris))

;module
(export-symbols '(+tri_size))
(export-classes '(Mesh Mesh-data Mesh-torus Mesh-sphere Mesh-cylinder Mesh-iso Mesh-obj))
(env-pop)
