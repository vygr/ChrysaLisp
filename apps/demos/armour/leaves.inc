;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the library of leaves: every leaf of every building, parts.inc,
; one of a few shapes, each made once at unit size, from 0 to 1 each way,
; and an instance of it, placed, turned and stretched to fit.
;
; A shape is made by the functions that make a building's details and
; walls, in a frame of unit size, so its faces, their order and their
; winding are those of every leaf of it: a box of a detail, (trim-box),
; :box; a box on a wall, (f-part), of the sides seen, :face; an opening,
; its reveal and its pane, (f-pane), :open; a sign or an awning, turned,
; :turned; a sheet, a railing or a roof, its own shape, :sheet; and a
; tree's, trees.inc, its trunk, :trunk, a clump of its crown, :crown, and
; a conifer's skirt of boughs, :tier.
;
; A vertex of a shape is as a building's, (solid-put), its marks codes:
; its kind, +skin_none the instance's, and of each of its two face marks where it
; comes from, a +leaf_mode times +leaf_axes and the axis of the shape it runs along:
; +leaf_mode_start from the instance's start on that axis, its world corner or its
; start on its face, +leaf_mode_own from the instance's own start of that mark,
; +leaf_mode_pane a window's bay or storey and how far across the pane. A face
; facing x is marked along z and up y, one facing y along x and z, one
; facing z along x and y, as the details and walls mark theirs.
;
; An instance: where its corner is and the building's hash, its turn, a
; quaternion x y z w as the GPU has it, its size and kind, its start on
; each axis and the faces of its shape it hides, a bit each, (wreck-mask),
; and its own start of each mark and its bay and storey. So a shape is
; one mesh, drawn of all its instances at once, whichever of its faces
; each shows; a vertex's place is marked with its face's bit. (leaf-expand) makes its
; vertices as the leaf's vertex shader does.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a face of a shape, six vertices, a +leaf_at each, where a vertex's place ends
;and its normal, no kind of its own; the least a size is divided by, the
;sides of a wall's piece, of an opening's
(defq +leaf_face (* 6 +leaf_at_size) +leaf_place_end (inc +leaf_at_place_last) +leaf_normal_end (inc +leaf_at_normal_last)
	+kind_none (n2d +skin_none) +leaf_tiny (/ +double_1 (n2d 1000000))
	+leaf_all ''(:front :back :left :right :top :bottom) +leaf_inner ''(:back :left :right :top :bottom))

(defun leaf-code (mode axis)
	; (leaf-code mode axis) -> double
	;a mark's code, of its +leaf_mode and its +leaf_axis
	(n2d (+ (* mode +leaf_axes) axis)))

(defun leaf-codes (v mode)
	; (leaf-codes v mode) -> v
	;each vertex of a shape its marks' codes, by the way its face faces,
	;+leaf_mode_pane a pane's, one of a kind of its own, the rest's kind the
	;instance's, its hash none, let go nowhere
	(defq i 0 n (length v))
	(while (< i n)
		(defq nx (abs (elem-get v (+ i +leaf_at_nx))) ny (abs (elem-get v (+ i +leaf_at_ny))) nz (abs (elem-get v (+ i +leaf_at_nz)))
			m (if (and (= mode +leaf_mode_start) (> (elem-get v (+ i +leaf_at_kind)) +kind_none)) +leaf_mode_pane mode)
			k (if (= m +leaf_mode_pane) (elem-get v (+ i +leaf_at_kind)) +kind_none))
		(bind '(ua va) (cond
			((and (>= nx ny) (>= nx nz)) (list +leaf_axis_z +leaf_axis_y))
			((>= ny nz) (list +leaf_axis_x +leaf_axis_z))
			((list +leaf_axis_x +leaf_axis_y))))
		(elem-set v (+ i +leaf_at_kind) k)
		(elem-set v (+ i +leaf_at_u) (leaf-code m ua))
		(elem-set v (+ i +leaf_at_v) (leaf-code m va))
		(elem-set v (+ i +leaf_at_hash) +double_0)
		(elem-set v (+ i +leaf_at_away) +double_2)
		(elem-set v (+ i +leaf_at_face) (n2d (<< 1 (/ i +leaf_face))))
		(setq i (+ i +leaf_at_size)))
	v)

(defun leaf-turned-faces (s)
	; (leaf-turned-faces s)
	;a unit box's six faces, each marked across and up it as a sign's or an
	;awning's are, from 0
	(defq x (const (doubles +double_1 +double_0 +double_0)) y (const (doubles +double_0 +double_1 +double_0))
		z (const (doubles +double_0 +double_0 +double_1)) h +double_1/2 mid (const (doubles +double_1/2 +double_1/2 +double_1/2))
		corners (list (doubles +double_0 +double_0) (doubles +double_1 +double_0) (doubles +double_1 +double_1) (doubles +double_0 +double_1)))
	(each (lambda ((n u v))
			(city-quad s
				(map (lambda ((a b)) (nums-add mid (nums-add (nums-scale n h) (nums-add (nums-scale u (- a h)) (nums-scale v (- b h)))))) corners)
				(list n n n n)
				(map (lambda ((a b)) (doubles +kind_none a b +double_0 +double_2)) corners)
				n))
		(list (list z x y) (list (nums-scale z +double_-1) x y) (list x z y) (list (nums-scale x +double_-1) z y)
			(list y x z) (list (nums-scale y +double_-1) x z))))

;a tree's trunk: its sides, how wide its top is of its foot; a clump of
;its crown: how far in its lumps come of its middle, and the faces of a
;twenty sided shape, by its corners, (leaf-crown-faces)
(defq +trunk_sides 7 +trunk_top (n2d 0.64) +crown_lump (n2d 0.3)
	;a tier's points round its rim, one out and one in, how far in, how much
	;higher, and how far up its underside goes in the middle
	+tier_rim 14 +tier_in (n2d 0.7) +tier_up (n2d 0.12) +tier_under (n2d 0.25)
	+crown_faces ''((0 11 5) (0 5 1) (0 1 7) (0 7 10) (0 10 11) (1 5 9) (5 11 4) (11 10 2) (10 7 6) (7 1 8)
		(3 9 4) (3 4 2) (3 2 6) (3 6 8) (3 8 9) (4 9 5) (2 4 11) (6 2 10) (8 6 7) (9 8 1)))

(defun leaf-tri (s a b c na nb nc)
	; (leaf-tri s a b c na nb nc)
	;a triangle, its corners and their normals, going round counter
	;clockwise seen from the way they face
	(defq m (const (doubles +kind_none +double_0 +double_0 +double_0 +double_2)))
	(if (>= (vec-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) (nums-add na (nums-add nb nc))) +double_0)
		(each (# (solid-put s %0 %1 m)) (list a b c) (list na nb nc))
		(each (# (solid-put s %0 %1 m)) (list a c b) (list na nc nb))))

(defun leaf-trunk-faces (s)
	; (leaf-trunk-faces s)
	;a tree's trunk at unit size, its sides narrowing to its top, open at
	;each end, its normals out from its middle
	(defq mid (const (doubles +double_1/2 +double_0 +double_1/2)) up (const (doubles +double_0 +double_1 +double_0))
		m (const (doubles +kind_none +double_0 +double_0 +double_0 +double_2))
		ways (map! (lambda () (defq a (/ (* (n2d (!)) +double_2pi) (n2d +trunk_sides))) (doubles (sin a) +double_0 (cos a)))
			'() 0 (inc +trunk_sides)))
	(each (lambda (a b)
			(defq foot_a (nums-add mid (nums-scale a +double_1/2)) foot_b (nums-add mid (nums-scale b +double_1/2))
				top_a (nums-add (nums-add mid up) (nums-scale a (* +double_1/2 +trunk_top)))
				top_b (nums-add (nums-add mid up) (nums-scale b (* +double_1/2 +trunk_top))))
			(city-quad s (list foot_a foot_b top_b top_a) (list a b b a) (list m m m m) (nums-add a b)))
		(slice ways 0 -2) (rest ways)))

(defun leaf-crown-faces (s)
	; (leaf-crown-faces s)
	;a clump of a tree's crown at unit size: the twenty sided shape's
	;faces each cut in four, each corner in from the round by how lumpy it
	;is there, of its way, so the corners it shares are the same; its
	;normals out from its middle
	(defq mid (const (doubles +double_1/2 +double_1/2 +double_1/2))
		g (/ (+ +double_1 (sqrt +double_5)) +double_2) o +double_1 z +double_0
		corners (map (# (vec-norm (apply (const doubles) %0)))
			(list (list (neg o) g z) (list o g z) (list (neg o) (neg g) z) (list o (neg g) z)
				(list z (neg o) g) (list z o g) (list z (neg o) (neg g)) (list z o (neg g))
				(list g z (neg o)) (list g z o) (list (neg g) z (neg o)) (list (neg g) z o)))
		at (lambda (d)
			(defq lump (* (sin (+ (* (first d) +double_3) +double_1)) (sin (+ (* (second d) +double_2) +double_2))
					(cos (* (third d) +double_3))))
			(nums-add mid (nums-scale d (* +double_1/2 (- +double_1 (* +crown_lump (+ +double_1/2 (* lump +double_1/2)))))))))
	(each (lambda ((i j k))
			(defq a (elem-get corners i) b (elem-get corners j) c (elem-get corners k)
				ab (vec-norm (nums-add a b)) bc (vec-norm (nums-add b c)) ca (vec-norm (nums-add c a)))
			(each (lambda ((x y z)) (leaf-tri s (at x) (at y) (at z) x y z))
				(list (list a ab ca) (list b bc ab) (list c ca bc) (list ab bc ca))))
		+crown_faces))

(defun leaf-tier-faces (s)
	; (leaf-tier-faces s)
	;a conifer's skirt of boughs at unit size: from its point down to a
	;rim out and in by turns, those in the higher, and up again under it,
	;its normals up and out, and down
	(defq top (const (doubles +double_1/2 +double_1 +double_1/2)) under (doubles +double_1/2 +tier_under +double_1/2) down (const (doubles +double_0 +double_-1 +double_0))
		rim (map! (lambda ()
				(defq a (/ (* (n2d (!)) +double_2pi) (n2d +tier_rim)) in (= (% (!) 2) 1) r (* +double_1/2 (if in +tier_in +double_1)))
				(list (doubles (+ +double_1/2 (* r (sin a))) (if in +tier_up +double_0) (+ +double_1/2 (* r (cos a))))
					(vec-norm (doubles (sin a) (const (n2d 0.6)) (cos a)))))
			'() 0 (inc +tier_rim)))
	(each (lambda ((a na) (b nb))
			(leaf-tri s top a b (vec-norm (nums-add na nb)) na nb)
			(leaf-tri s under a b down down down))
		(slice rim 0 -2) (rest rim)))

(defun leaf-make (key)
	; (leaf-make key) -> doubles
	;a shape by its key, made at unit size: "box", "face" and its sides,
	;"open" and its pane's kind, "turned", "far", a section as it is seen
	;far off, each of its sides a bay and a storey
	(defq s (solid-make) hooks (list *leaf_box* *leaf_face* *live_cut*) mode +leaf_mode_start)
	(setq *leaf_box* :nil *leaf_face* :nil *live_cut* :nil)
	(defq words (split key " ") what (first words))
	(cond
		((eql what "box") (trim-box s +double_0 +double_0 +double_0 +double_1 +double_1 +double_1 +kind_none +double_0 :t))
		((eql what "face") (f-part s *leaf_frame* +double_0 +double_1 +double_0 +double_1 +double_0 +double_1 +kind_none +double_0
			(if (eql (second words) "all") +leaf_all +leaf_inner)))
		((eql what "open")
			(f-part s *leaf_frame* +double_0 +double_1 +double_0 +double_1 +double_0 +double_1 +kind_none +double_0 +leaf_inner)
			(f-pane s *leaf_frame* +double_0 +double_1 +double_0 +double_1 +double_1 (n2d (str-to-num (second words))) +double_0 +double_0 +double_0))
		((eql what "turned") (setq mode +leaf_mode_own) (leaf-turned-faces s))
		((eql what "far") (setq mode +leaf_mode_pane) (trim-box s +double_0 +double_0 +double_0 +double_1 +double_1 +double_1 +kind_none +double_0 :t))
		((eql what "trunk") (leaf-trunk-faces s))
		((eql what "crown") (leaf-crown-faces s))
		((eql what "tier") (leaf-tier-faces s)))
	(bind '(*leaf_box* *leaf_face* *live_cut*) hooks)
	(leaf-codes (solid-verts s) mode))

(defun leaf-masked (v mask)
	; (leaf-masked v mask) -> doubles
	;a shape's faces, those of the bits of mask, in their order
	(defq out (list) i 0 f 0 n (length v))
	(while (< i n)
		(if (/= (logand mask (<< 1 f)) 0) (push out (slice v i (+ i +leaf_face))))
		(setq i (+ i +leaf_face) f (inc f)))
	(if (nempty? out) (apply (const cat) out) (doubles)))

(defun leaf-shape (key)
	; (leaf-shape key) -> doubles
	;a shape by its key, made the first time it is wanted
	(unless (defq v (. *leaf_shapes* :find key))
		(. *leaf_shapes* :insert key (setq v (leaf-make key))))
	v)

(defun leaf-corners (key)
	; (leaf-corners key) -> :nil | doubles
	;the corners of a shape at unit size that does not fill its box, 3
	;numbers each, for the box baked of what is of it, (:leaf_verts): a
	;sheet's, a panel of a shed's roof, half a gable. Kept once made
	(when (starts-with "sheet" key)
		(unless (defq verts (. *leaf_corners* :find key))
			(. *leaf_corners* :insert key (setq verts
				(apply (const cat) (map (# (slice %0 +leaf_at_place_first +leaf_place_end)) (partition (leaf-shape key) +leaf_at_size))))))
		verts))

(defun leaf-sheet (v lo hi)
	; (leaf-sheet v lo hi) -> key
	;a sheet's own shape, its vertices v from lo to hi, at unit size, each
	;face's bit in their places as the others' have, (leaf-codes), its
	;marks' codes by the world axis each of its faces' marks run along, as
	;the details' are; kept by a key of its shape
	(defq s (nums-max (nums-sub hi lo) (const (doubles +leaf_tiny +leaf_tiny +leaf_tiny))) out (cat v) i 0 n (length v))
	(while (< i n)
		(defq p (nums-div (nums-sub (slice v (+ i +leaf_at_place_first) (+ i +leaf_place_end)) lo) s) m (vec-norm (nums-mul (slice v (+ i +leaf_at_normal_first) (+ i +leaf_normal_end)) s)))
		(elem-set out (+ i +leaf_at_x) (first p)) (elem-set out (+ i +leaf_at_y) (second p)) (elem-set out (+ i +leaf_at_z) (third p))
		(elem-set out (+ i +leaf_at_face) (n2d (<< 1 (/ i +leaf_face))))
		(elem-set out (+ i +leaf_at_nx) (first m)) (elem-set out (+ i +leaf_at_ny) (second m)) (elem-set out (+ i +leaf_at_nz) (third m))
		(elem-set out (+ i +leaf_at_kind) +kind_none) (elem-set out (+ i +leaf_at_hash) +double_0) (elem-set out (+ i +leaf_at_away) +double_2)
		(setq i (+ i +leaf_at_size)))
	;each face's marks, six vertices, by the axis they run along
	(setq i 0)
	(while (< i n)
		(each (lambda (f)
				(defq a (some (lambda (a)
						(defq j i)
						(while (and (< j (+ i 72)) (< j n) (< (abs (- (elem-get v (+ j f)) (elem-get v (+ j +leaf_at_place_first a)))) +leaf_tiny)) (setq j (+ j +leaf_at_size)))
						(if (>= j (min n (+ i 72))) a))
					(list +leaf_axis_x +leaf_axis_y +leaf_axis_z)))
				(defq j i)
				(while (and (< j (+ i 72)) (< j n)) (elem-set out (+ j f) (leaf-code +leaf_mode_start (ifn a +leaf_axis_x))) (setq j (+ j +leaf_at_size))))
			(list +leaf_at_u +leaf_at_v))
		(setq i (+ i 72)))
	(defq key (cat "sheet " (str (map (# (n2i (floor (+ (* %0 (const (n2d 100000))) +double_1/2)))) out))))
	(unless (. *leaf_shapes* :find key) (. *leaf_shapes* :insert key out))
	key)

(defun leaf-mark (code l p start own cell)
	; (leaf-mark code l p start own cell) -> double
	(defq a (% code +leaf_axes))
	(case (/ code +leaf_axes)
		(+leaf_mode_start (+ (elem-get start a) (elem-get p a)))
		(+leaf_mode_own (+ own (elem-get p a)))
		(:t (+ cell (* (elem-get l a) +pane_most)))))

(defun leaf-expand (key inst)
	; (leaf-expand key inst) -> doubles
	;an instance of a shape made into its vertices, as its vertex shader
	;makes them
	(enum-bind +inst inst id kind hide u0 v0 ci cj)
	(defq hide (n2i hide) v (leaf-shape key)
		v (if (= hide 0) v (leaf-masked v (logand (lognot hide) 63))) out (cat v) n (length v) turn (wreck-inst-turn inst) size (slice inst +inst_dims_first (const (inc +inst_dims_last)))
		at (slice inst +inst_at_first (const (inc +inst_at_last))) start (slice inst +inst_start_first (const (inc +inst_start_last))) ps (list) ns (list) i 0
		div (nums-max size (const (doubles +leaf_tiny +leaf_tiny +leaf_tiny))))
	(while (< i n)
		(push ps (nums-mul (slice v (+ i +leaf_at_place_first) (+ i +leaf_place_end)) size))
		(push ns (nums-div (slice v (+ i +leaf_at_normal_first) (+ i +leaf_normal_end)) div))
		(setq i (+ i +leaf_at_size)))
	(defq wps (partition (quat-vec3-rot turn (apply (const cat) ps)) 3) wns (partition (quat-vec3-rot turn (apply (const cat) ns)) 3) i 0)
	(each (lambda (p wp wn)
			(defq w (nums-add at wp) wn (vec-norm wn) l (slice v (+ i +leaf_at_place_first) (+ i +leaf_place_end)) k (elem-get v (+ i +leaf_at_kind)))
			(elem-set out (+ i +leaf_at_x) (first w)) (elem-set out (+ i +leaf_at_y) (second w)) (elem-set out (+ i +leaf_at_z) (third w))
			(elem-set out (+ i +leaf_at_nx) (first wn)) (elem-set out (+ i +leaf_at_ny) (second wn)) (elem-set out (+ i +leaf_at_nz) (third wn))
			(elem-set out (+ i +leaf_at_kind) (if (> k +kind_none) k kind))
			(elem-set out (+ i +leaf_at_u) (leaf-mark (n2i (elem-get v (+ i +leaf_at_u))) l p start u0 ci))
			(elem-set out (+ i +leaf_at_v) (leaf-mark (n2i (elem-get v (+ i +leaf_at_v))) l p start v0 cj))
			(elem-set out (+ i +leaf_at_face) +double_1)
			(elem-set out (+ i +leaf_at_hash) id)
			(setq i (+ i +leaf_at_size)))
		ps wps wns)
	out)
