;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a ray through the world, ./names.inc: from wall to wall of the
; biggest empty thing it is in, all the cells about an empty one that are
; too, or a block or a voxel, so what it comes to is met exactly, and by which face.
;
; A place is in voxels. Which voxel a ray is in is kept as whole numbers in
; floats, and only the one it goes into next is worked out from the place,
; so no rounding ever leaves it in the one it has gone out of.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")
(import "./lean.shader")
(import "lib/gpu/shaders/kind.shader")

;the world's pictures, a +vox_map each, and what each attribute is of,
;*vox_stuffs*
(deftexture voxels)
(deftexture cells)
(deftexture inks)
(deftexture leans)
(deftexture lamps)
(deftexture colours)

(defconst steps_most 512
	;the 2 by 2 voxels at the low corner of a byte, which is two rows of 4
	quad 0x33
	slight "0.0000001"
	;how far in from where it was carved the surface of what is smooth is
	;taken to be, a little more than a voxel's middle is from its corner, so
	;all of it is in voxels that are there, and how far in from its walls a
	;ray is held to be in a voxel
	sunk 0.9 hair 0.002
	;how many voxels a ray goes on through what it starts in, that the surface
	;it leaves is in, before that surface is looked for
	leaving 3.0
	;how much two ways out spread or close in by before they are taken to
	along_by 0.05
	;how square to the voxels a face is that is taken to be so
	square_by 0.9995
	;what a block's byte of how far off may be out by, and a little over
	face_spare 0.15
	voxels_px (vec2 (/ 1.0 (float +vox_wide)) (/ 1.0 (float +vox_high)))
	cells_px (vec2 (/ 1.0 (float +vox_cells_wide)) (/ 1.0 (float +vox_cells_high))))

;one channel of a pixel, 0 to 1, as the byte it is
(defun as-byte :int (:float c)
	(int (+ (* c (float +vox_byte)) 0.5)))

;where the int a voxel's bit is in is in its picture, and that bit of it
(defun int-px :vec2 (:int x y z)
	(defq cz (>> z +vox_cell_bits) n (logior (logand (>> z 1) 1) (logand (>> x 1) 2) (logand y 4) (<< (logand z 4) 1)))
	(* (+ (vec2 (float (+ (* (cell-across (>> x +vox_cell_bits) cz) +vox_px) (logand n +vox_px_low))) (float (+ (* (cell-down (>> y +vox_cell_bits) cz) +vox_px) (>> n +vox_px_bits)))) 0.5) voxels_px))

(defun bit-of :bool (:vec4 p :int x y z)
	(defq b (logior (logand x +vox_px_low) (<< (logand y +vox_px_low) +vox_bit_y_at) (<< (logand z 1) +vox_bit_z_at))
		c (cond ((< b 8) (:z p)) ((< b 16) (:y p)) ((< b 24) (:x p)) (:t (:w p))))
	(/= (logand (>> (as-byte c) (logand b 7)) 1) 0))

;the attribute of the cell a voxel is in, and its blocks
(defun cell-at :vec4 (:int x y z)
	(defq cz (>> z +vox_cell_bits))
	(texture cells (* (+ (vec2 (float (cell-across (>> x +vox_cell_bits) cz)) (float (cell-down (>> y +vox_cell_bits) cz))) 0.5) cells_px)))

;is a voxel that is there of its cell's ink, or else of its paper
(defun inked :bool (:int x y z)
	(bit-of (texture inks (int-px x y z)) x y z))

;is one that is there seen through, its colour none
(defun clear :bool (:vec4 c :int x y z)
	(defq paper (as-byte (:z c)) ink (as-byte (:w c)))
	(if (and (/= paper +vox_mat_none) (/= ink +vox_mat_none)) (return :nil))
	(= (if (inked x y z) ink paper) +vox_mat_none))

;is there a voxel at a place in the cube, to be seen
(defun solid :bool (:int x y z)
	(if (not (bit-of (texture voxels (int-px x y z)) x y z)) (return :nil))
	(not (clear (cell-at x y z) x y z)))

;how many voxels each way the empty thing is that has this voxel, 0 for
;one that is there, and how many of them there are on each side of it but
;itself: an empty cell has those about it that are empty too
(defun room-at :vec2 (:int x y z)
	(defq c (cell-at x y z))
	(when (= (as-byte (:y c)) 0)
		(defq side (* (float +vox_cell) (float (- (as-byte (:z c)) 1))))
		(return (vec2 (float +vox_cell) side)))
	(if (= (logand (>> (as-byte (:y c)) (logior (logand (>> x 2) 1) (logand (>> y 1) 2) (logand z 4))) 1) 0)
		(return (vec2 (float +vox_block) 0.0)))
	;the int read for the one voxel has all 8 of the 2 by 2 by 2 it is of,
	;the same bits of a byte of each of its two slices
	(defq held (texture voxels (int-px x y z)) both (if (= (logand y 2) 0) (logior (as-byte (:z held)) (as-byte (:x held))) (logior (as-byte (:y held)) (as-byte (:w held)))))
	(vec2 (cond
		((= (logand (>> both (logand x 2)) quad) 0) 2.0)
		((not (bit-of held x y z)) 1.0)
		((clear c x y z) 1.0)
		(:t 0.0)) 0.0))

;the way out of a block, and how far off a surface its middle is
(defun lean-of :vec4 (:vec3 b)
	(defq x (logand (int (:x b)) +vox_blocks_low) y (logand (int (:y b)) +vox_blocks_low) z (logand (int (:z b)) +vox_blocks_low)
		p (texture leans (/ (+ (vec2 (float (+ x (* (logand z +vox_leans_slices_low) +vox_blocks)))
			(float (+ y (* (>> z +vox_leans_slices_bits) +vox_blocks)))) 0.5) (vec2 (float +vox_leans_wide) (float +vox_leans_high)))))
	(lean-unpack (as-byte (:z p)) (as-byte (:y p)) (as-byte (:x p)) (as-byte (:w p))))

;those of a place, blended of the eight blocks about it: each has a plane,
;its own surface as near as it knows, and how far off that the place is is
;what is blended, the nearer a block is to its surface the more of it. By a
;wall the world ends at, which the bits of +vox_ends, the last block goes on
;as it is, and none of the other side is in it
(defun lean-at :vec4 (:vec3 p :int which)
	(defq q (- (/ p (float +vox_block)) 0.5) i (floor q) f (- q i) out (vec4 0.0) all 0.0)
	(for (k 0 8)
		(defq o (vec3 (float (logand k 1)) (float (logand (>> k 1) 1)) (float (>> k 2))) w (vec3 (if (> (:x o) 0.5) (:x f) (- 1.0 (:x f))) (if (> (:y o) 0.5) (:y f) (- 1.0 (:y f))) (if (> (:z o) 0.5) (:z f) (- 1.0 (:z f)))))
		(defq on_block (+ i o))
		(if (/= which 0) (setq on_block (floor (held-in on_block (float +vox_blocks) which))))
		(defq of (lean-of on_block) off (+ (:w of) (* (float +vox_block) (dot (:xyz of) (- q on_block))))
			much (/ (+ (* (:x w) (:y w) (:z w)) 0.0001) (+ 1.0 (* (:w of) (:w of)))))
		(setq all (+ all much) out (+ out (* much (vec4 (:xyz of) off)))))
	(/ out all))

;how far in from where it was carved a flat face is taken to be: if it is
;square to the voxels a little out, so what is met is the voxels' own faces, and
;it goes on into those that are not smooth, or as far as the stair of one that
;slants comes out of it
(defun face-sunk :float (:vec3 way)
	(defq on_way (abs way))
	(if (> (max (:x on_way) (max (:y on_way) (:z on_way))) square_by) (- face_spare) (+ face_spare (* 0.5 (+ (:x on_way) (:y on_way) (:z on_way))))))

;a block's own face, and how far off it a place is, both by blocks
(defun face-at :vec4 (:vec3 q on_block)
	(defq of (lean-of on_block))
	(vec4 (:xyz of) (+ (:w of) (face-sunk (:xyz of)) (* (float +vox_block) (dot (:xyz of) (- q on_block))))))

;how much two faces' ways out spread, from the block of the one to that of the
;other, below 0 if they close in
(defun spread-of :float (:vec4 face_a :vec3 block_a :vec4 face_b :vec3 block_b)
	(dot (- (:xyz face_a) (:xyz face_b)) (- block_a block_b)))

;those of a place on what is faceted: the planes of the same eight are not
;blended but meet. Two whose ways out spread meet outwards, at an edge, so a
;place is out of the solid by whichever it is the further out of. Two whose
;ways close in meet in a corner, so it is in the solid if it is in either. Of
;two that lie along the edge itself neither can be told, and others tell of
;it. The ones that meet the block's own at an edge are put together so first,
;and the ones that meet it in a corner, and those two with it last
(defun facet-at :vec4 (:vec3 p :int which)
	(defq q (- (/ p (float +vox_block)) 0.5) i (floor q) own (floor (+ q 0.5)))
	(if (/= which 0) (setq own (floor (held-in own (float +vox_blocks) which))))
	(defq face_of (face-at q own) edge (vec4 (:xyz face_of) -1000.0) edge_on own nook (vec4 (:xyz face_of) 1000.0) nook_on own)
	(for (k 0 8)
		(defq on_block (+ i (vec3 (float (logand k 1)) (float (logand (>> k 1) 1)) (float (>> k 2)))))
		(if (/= which 0) (setq on_block (floor (held-in on_block (float +vox_blocks) which))))
		(defq of (face-at q on_block) spread (spread-of of on_block face_of own))
		(cond
			((> spread along_by)
				(if (= (< (spread-of of on_block edge edge_on) (- along_by)) (< (:w of) (:w edge)))
					(setq edge of edge_on on_block)))
			((< spread (- along_by))
				(if (= (> (spread-of of on_block nook nook_on) along_by) (> (:w of) (:w nook)))
					(setq nook of nook_on on_block)))
			(:t (setq spread 0.0))))
	(defq over (if (> (:w edge) (:w face_of)) edge face_of) under (if (< (:w nook) (:w face_of)) nook face_of))
	(if (> (spread-of nook nook_on edge edge_on) along_by)
		(if (> (:w edge) (:w under)) edge under)
		(if (< (:w nook) (:w over)) nook over)))

;the way out of what is smooth, by how its cell is, the bits of +vox_is, and
;how far off its surface a place is
(defun smooth-at :vec4 (:vec3 p :int which how)
	(if (= (logand how +vox_is_faceted) 0) (+ (lean-at p which) (vec4 0.0 0.0 0.0 sunk)) (facet-at p which)))

;how far off that a place is taken to be, below 0 in it
(defun off-at :float (:vec3 p :int which how)
	(:w (smooth-at p which how)))

;how far off a ray meets a voxel, and which face it came in by, a +vox_face:
;if it began in one that is by, the wall of the world it came in at, where a
;thing that goes on past that is cut, or none if it began within; how many steps it took; and 1 if it met one.
;If fine, one of a cell that is smooth is met where the surface that goes
;through it is, not at its face, and is gone through if that is missed: the
;face is then within, and the place is in the voxel, but for a face of what is
;faceted that is that of the voxel. which is the ways the
;world ends, the bits of +vox_ends.
(defun march :vec4 (:vec3 from way :float far :bool fine :float by :int which)
	(defq d (no-zero way slight)
		inv (/ (vec3 1.0) d)
		on (walls-on d)
		v (floor from) gone 0.0 face by last 0.0 came by cut (not (is-kind by +vox_face_none)) inside (and fine (not cut)) how 0
		;a way that is not 1 long goes as many voxels in 1 as it is long
		leave (/ leaving (length way)))
	(for (i 0 steps_most)
		(defq room (room-at (logand (int (:x v)) +vox_low) (logand (int (:y v)) +vox_low) (logand (int (:z v)) +vox_low)) s (:x room) side (:y room))
		(defq full (= s 0.0))
		(when full
			(if fine (setq how (as-byte (:x (cell-at (logand (int (:x v)) +vox_low) (logand (int (:y v)) +vox_low) (logand (int (:z v)) +vox_low))))))
			(if (= (logand how +vox_is_smooth) 0)
				(return (vec4 gone face (float i) 1.0)))
			(if (and cut (= gone 0.0) (<= (off-at from which how) 0.0))
				(return (vec4 0.0 by (float i) 1.0)))
			(setq s 1.0 last gone came face))
		(if (or (not full) (> gone leave)) (setq inside :nil))
		(defq lo (- (* (floor (/ v s)) s) side) wide (+ s side side) walls (* (- (+ lo (* on wide)) from) inv))
		(cond
			((and (<= (:x walls) (:y walls)) (<= (:x walls) (:z walls))) (setq gone (:x walls) face (float +vox_face_x)))
			((<= (:y walls) (:z walls)) (setq gone (:y walls) face (float +vox_face_y)))
			(:t (setq gone (:z walls) face (float +vox_face_z))))
		(when (and full (not inside))
			;most are missed, so where it goes out is asked first
			(defq b (off-at (+ from (* d gone)) which how))
			(when (<= b 0.0)
				(defq a (off-at (+ from (* d last)) which how))
				;what is flat and square is the face of the voxel itself
				(if (and (<= a 0.0) (/= (logand how +vox_is_faceted) 0) (not (is-kind came +vox_face_none)))
					(return (vec4 last came (float i) 1.0)))
				(return (vec4 (clamp (if (<= a 0.0) last (mix last gone (/ a (- a b)))) (+ last hair) (max (+ last hair) (- gone hair))) (float +vox_face_within) (float i) 1.0))))
		(if (>= gone far) (return (vec4 far (float +vox_face_none) (float i) 0.0)))
		(setq v (clamp (floor (+ from (* d gone))) lo (+ lo (vec3 (- wide 1.0)))))
		(cond
			((is-kind face +vox_face_x) (setq (:x v) (if (> (:x on) 0.5) (+ (:x lo) wide) (- (:x lo) 1.0))))
			((is-kind face +vox_face_y) (setq (:y v) (if (> (:y on) 0.5) (+ (:y lo) wide) (- (:y lo) 1.0))))
			(:t (setq (:z v) (if (> (:z on) 0.5) (+ (:z lo) wide) (- (:z lo) 1.0))))))
	(vec4 far (float +vox_face_none) (float steps_most) 0.0))
