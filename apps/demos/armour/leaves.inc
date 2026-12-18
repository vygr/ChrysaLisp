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
; :turned; and a sheet, a railing or a roof, its own shape, :sheet.
;
; A vertex of a shape is as a building's, (solid-put), its marks codes:
; its kind, 0 the instance's, and of each of its two face marks where it
; comes from, the mode times 4 and the axis of the shape it runs along:
; mode 0 from the instance's start on that axis, its world corner or its
; start on its face, mode 1 from the instance's own start of that mark,
; mode 2 a window's bay or storey and how far across the pane. A face
; facing x is marked along z and up y, one facing y along x and z, one
; facing z along x and y, as the details and walls mark theirs.
;
; An instance: where its corner is and the building's hash, its turn, a
; quaternion x y z w as the GPU has it, its size and kind, its start on each axis, and its own
; start of each mark and its bay and storey. (leaf-expand) makes its
; vertices as the leaf's vertex shader does.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a vertex of a shape, a face, the least a size is divided by, the sides of a
;wall's piece, of an opening's
(defq +leaf_vert 12 +leaf_face 72 +leaf_tiny (/ +double_1 (n2d 1000000))
	+leaf_all ''(:front :back :left :right :top :bottom) +leaf_inner ''(:back :left :right :top :bottom))

(defun leaf-codes (v mode)
	; (leaf-codes v mode) -> v
	;each vertex of a shape its marks' codes, by the way its face faces,
	;mode 2 a pane's, one of a kind of its own, the rest's kind the
	;instance's, its hash none, let go nowhere
	(defq i 0 n (length v))
	(while (< i n)
		(defq nx (abs (elem-get v (+ i 4))) ny (abs (elem-get v (+ i 5))) nz (abs (elem-get v (+ i 6)))
			m (if (and (= mode 0) (> (elem-get v (+ i 7)) +double_0)) 2 mode)
			k (if (= m 2) (elem-get v (+ i 7)) +double_0))
		(bind '(ua va) (cond ((and (>= nx ny) (>= nx nz)) '(2 1)) ((>= ny nz) '(0 2)) ('(0 1))))
		(elem-set v (+ i 7) k)
		(elem-set v (+ i 8) (n2d (+ (* m 4) ua)))
		(elem-set v (+ i 9) (n2d (+ (* m 4) va)))
		(elem-set v (+ i 10) +double_0)
		(elem-set v (+ i 11) +double_2)
		(setq i (+ i +leaf_vert)))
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
				(map (lambda ((a b)) (doubles +double_0 a b +double_0 +double_2)) corners)
				n))
		(list (list z x y) (list (nums-scale z +double_-1) x y) (list x z y) (list (nums-scale x +double_-1) z y)
			(list y x z) (list (nums-scale y +double_-1) x z))))

(defun leaf-make (key)
	; (leaf-make key) -> doubles
	;a shape by its key, made at unit size: "box", "face" and its sides,
	;"open" and its pane's kind, "turned"
	(defq s (solid-make) hooks (list *leaf_box* *leaf_face* *live_cut*) mode 0)
	(setq *leaf_box* :nil *leaf_face* :nil *live_cut* :nil)
	(defq words (split key " ") what (first words))
	(cond
		((eql what "box") (trim-box s +double_0 +double_0 +double_0 +double_1 +double_1 +double_1 +double_0 +double_0 :t))
		((eql what "face") (f-part s *leaf_frame* +double_0 +double_1 +double_0 +double_1 +double_0 +double_1 +double_0 +double_0
			(if (eql (second words) "all") +leaf_all +leaf_inner)))
		((eql what "open")
			(f-part s *leaf_frame* +double_0 +double_1 +double_0 +double_1 +double_0 +double_1 +double_0 +double_0 +leaf_inner)
			(f-pane s *leaf_frame* +double_0 +double_1 +double_0 +double_1 +double_1 (n2d (str-to-num (second words))) +double_0 +double_0 +double_0))
		((eql what "turned") (setq mode 1) (leaf-turned-faces s)))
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

(defun leaf-key (key mask)
	; (leaf-key key mask) -> key
	;the key of a shape with only some of its faces, (leaf-masked)
	(cat key "/" (str mask)))

(defun leaf-base (key)
	; (leaf-base key) -> key
	;the key of the whole shape a shape of some of its faces is of
	(if (defq at (find "/" key)) (slice key 0 at) key))

(defun leaf-whole (key)
	; (leaf-whole key) -> doubles
	;a whole shape by its key, made the first time it is wanted
	(unless (defq v (. *leaf_shapes* :find key))
		(. *leaf_shapes* :insert key (setq v (leaf-make key))))
	v)

(defun leaf-shape (key)
	; (leaf-shape key) -> doubles
	;a shape by its key, made the first time it is wanted: one of some of
	;its faces, (leaf-key), of the whole shape's
	(cond
		((defq at (find "/" key))
			(unless (defq v (. *leaf_shapes* :find key))
				(. *leaf_shapes* :insert key (setq v (leaf-masked (leaf-whole (slice key 0 at)) (str-to-num (slice key (inc at) -1))))))
			v)
		((leaf-whole key))))

(defun leaf-sheet (v lo hi)
	; (leaf-sheet v lo hi) -> key
	;a sheet's own shape, its vertices v from lo to hi, at unit size, its
	;marks' codes by the world axis each of its faces' marks run along, as
	;the details' are; kept by a key of its shape
	(defq s (nums-max (nums-sub hi lo) (const (doubles +leaf_tiny +leaf_tiny +leaf_tiny))) out (cat v) i 0 n (length v))
	(while (< i n)
		(defq p (nums-div (nums-sub (slice v i (+ i 3)) lo) s) m (vec-norm (nums-mul (slice v (+ i 4) (+ i 7)) s)))
		(elem-set out i (first p)) (elem-set out (inc i) (second p)) (elem-set out (+ i 2) (third p))
		(elem-set out (+ i 4) (first m)) (elem-set out (+ i 5) (second m)) (elem-set out (+ i 6) (third m))
		(elem-set out (+ i 7) +double_0) (elem-set out (+ i 10) +double_0) (elem-set out (+ i 11) +double_2)
		(setq i (+ i +leaf_vert)))
	;each face's marks, six vertices, by the axis they run along
	(setq i 0)
	(while (< i n)
		(each (lambda (f)
				(defq a (some (lambda (a)
						(defq j i)
						(while (and (< j (+ i 72)) (< j n) (< (abs (- (elem-get v (+ j f)) (elem-get v (+ j a)))) +leaf_tiny)) (setq j (+ j +leaf_vert)))
						(if (>= j (min n (+ i 72))) a))
					'(0 1 2)))
				(defq j i)
				(while (and (< j (+ i 72)) (< j n)) (elem-set out (+ j f) (n2d (ifn a 0))) (setq j (+ j +leaf_vert))))
			'(8 9))
		(setq i (+ i 72)))
	(defq key (cat "sheet " (str (map (# (n2i (floor (+ (* %0 (const (n2d 100000))) +double_1/2)))) out))))
	(unless (. *leaf_shapes* :find key) (. *leaf_shapes* :insert key out))
	key)

(defun leaf-inst (at turn size kind id start u0 v0 ci cj)
	; (leaf-inst at turn size kind id start u0 v0 ci cj) -> doubles
	(doubles (first at) (second at) (third at) id (second turn) (third turn) (elem-get turn 3) (first turn)
		(first size) (second size) (third size) kind (first start) (second start) (third start) +double_0 u0 v0 ci cj))

(defun leaf-mark (code l p start own cell)
	; (leaf-mark code l p start own cell) -> double
	(defq a (% code 4))
	(case (/ code 4)
		(0 (+ (elem-get start a) (elem-get p a)))
		(1 (+ own (elem-get p a)))
		(:t (+ cell (* (elem-get l a) +pane_most)))))

(defun leaf-expand (key inst)
	; (leaf-expand key inst) -> doubles
	;an instance of a shape made into its vertices, as its vertex shader
	;makes them
	(defq v (leaf-shape key) out (cat v) n (length v) turn (doubles (elem-get inst 7) (elem-get inst 4) (elem-get inst 5) (elem-get inst 6)) size (slice inst 8 11)
		at (slice inst 0 3) start (slice inst 12 15) ps (list) ns (list) i 0
		div (nums-max size (const (doubles +leaf_tiny +leaf_tiny +leaf_tiny))))
	(while (< i n)
		(push ps (nums-mul (slice v i (+ i 3)) size))
		(push ns (nums-div (slice v (+ i 4) (+ i 7)) div))
		(setq i (+ i +leaf_vert)))
	(defq wps (partition (quat-vec3-rot turn (apply (const cat) ps)) 3) wns (partition (quat-vec3-rot turn (apply (const cat) ns)) 3) i 0)
	(each (lambda (p wp wn)
			(defq w (nums-add at wp) wn (vec-norm wn) l (slice v i (+ i 3)) k (elem-get v (+ i 7)))
			(elem-set out i (first w)) (elem-set out (inc i) (second w)) (elem-set out (+ i 2) (third w))
			(elem-set out (+ i 4) (first wn)) (elem-set out (+ i 5) (second wn)) (elem-set out (+ i 6) (third wn))
			(elem-set out (+ i 7) (if (> k +double_0) k (elem-get inst 11)))
			(elem-set out (+ i 8) (leaf-mark (n2i (elem-get v (+ i 8))) l p start (elem-get inst 16) (elem-get inst 18)))
			(elem-set out (+ i 9) (leaf-mark (n2i (elem-get v (+ i 9))) l p start (elem-get inst 17) (elem-get inst 19)))
			(elem-set out (+ i 10) (elem-get inst 3))
			(setq i (+ i +leaf_vert)))
		ps wps wns)
	out)
