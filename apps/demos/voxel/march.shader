;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a ray through the world, ./names.inc: from wall to wall of the
; biggest empty thing it is in, all the cells about an empty one that are
; too, or a block or a voxel, so what it comes to is met exactly, and by which face.
;
; A place is in voxels. Which voxel a ray is in is kept as whole numbers in
; floats, and only the one it goes into next is worked out from the place,
; so no rounding ever leaves it in the one it has gone out of.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./tree.shader")
(import "lib/gpu/shaders/kind.shader")

;the lamps hung in each room of the world, and what each attribute is of,
;*vox_stuffs*
(deftexture lamps)
(deftexture colours)

(defconst steps_most 512
	;the 2 by 2 voxels at the low corner of a byte, which is two rows of 4
	quad 0x33
	slight "0.0000001"
	;how far in from its walls a ray is held to be in a voxel
	hair 0.002
	;how many voxels a ray goes on through what it starts in, that the surface
	;it leaves is in, before that surface is looked for
	leaving 3.0
	;how much two ways out spread or close in by before they are taken to
	along_by 0.05
	;how square to the voxels a face is that is taken to be so
	square_by 0.9995
	;what a block's byte of how far off may be out by, and a little over
	face_spare 0.15)

;one channel of a pixel, 0 to 1, as the byte it is
(defun as-byte :int (:float c)
	(int (+ (* c (float +vox_byte)) 0.5)))

;is a voxel that is there of its cell's ink, or else of its paper
(defun inked :bool (:int x y z)
	(bit-of (inks-of (elem-get tree (+ (cell-of x y z) 1)) x y z) x y z))

;is one that is there seen through, its colour none, by its cell's two ints
(defun clear :bool (:int head rest_at x y z)
	(defq paper (paper-of head) ink (ink-of head))
	(if (and (/= paper +vox_mat_none) (/= ink +vox_mat_none)) (return :nil))
	(= (if (bit-of (inks-of rest_at x y z) x y z) ink paper) +vox_mat_none))

;is there a voxel at a place in the cube, to be seen
(defun solid :bool (:int x y z)
	(defq cell (cell-of x y z) head (elem-get tree cell))
	(if (= (blocks-of head) 0) (return :nil))
	(defq rest_at (elem-get tree (+ cell 1)))
	(if (not (bit-of (voxels-of rest_at x y z) x y z)) (return :nil))
	(not (clear head rest_at x y z)))

;what is said of a voxel half as big, by its number each way and the cell it is
;in: in one that is split the first int of the one of its eight that has it, and
;else of the cell itself
(defun split-head :int (:int cell x y z)
	(defq rest_at (elem-get tree (+ cell 1)))
	(if (= (logand rest_at +vox_has_split) 0) (elem-get tree cell) (elem-get pool (child-of rest_at x y z))))

;and is one that is there of its cell's ink, or else of its paper
(defun split-inked :bool (:int cell x y z)
	(defq rest_at (elem-get tree (+ cell 1)))
	(if (= (logand rest_at +vox_has_split) 0) (return (inked (>> x 1) (>> y 1) (>> z 1))))
	(bit-of (inks-of (elem-get pool (+ (child-of rest_at x y z) 1)) x y z) x y z))

;is there one of those to be seen
(defun split-solid :bool (:int x y z)
	(defq cell (cell-of (>> x 1) (>> y 1) (>> z 1)) rest_at (elem-get tree (+ cell 1)))
	(if (= (logand rest_at +vox_has_split) 0) (return (solid (>> x 1) (>> y 1) (>> z 1))))
	(defq child (child-of rest_at x y z) head (elem-get pool child) kept (elem-get pool (+ child 1)))
	(if (= (blocks-of head) 0) (return :nil))
	(if (not (bit-of (voxels-of kept x y z) x y z)) (return :nil))
	(not (clear head kept x y z)))

;what is at a voxel half as big, by its number each way: how many of those each
;way the empty thing is that has it, and how many of them there are on each
;side of it but itself, an empty cell having those about it that are empty too.
;If there is a voxel, 0, how many each way that is, 2 but where the cell is
;split, and how its cell is, the bits of +vox_is. And of a cell that is split
;where what it keeps is, else below 0. Not near, none is
(defun room-at :vec4 (:int hx hy hz :bool near)
	(defq x (>> hx 1) y (>> hy 1) z (>> hz 1) cell (cell-of x y z) head (elem-get tree cell) big (float +vox_split) place -1.0)
	(when (= (blocks-of head) 0)
		(return (vec4 (* big (float +vox_cell)) (* big (float +vox_cell) (float (- (paper-of head) 1))) 0.0 place)))
	(defq rest_at (elem-get tree (+ cell 1)))
	(when (and near (/= (logand rest_at +vox_has_split) 0))
		(defq child (child-of rest_at hx hy hz))
		(setq place (float (logand rest_at +vox_place_low)) head (elem-get pool child) rest_at (elem-get pool (+ child 1)) x hx y hy z hz big 1.0)
		(if (= (blocks-of head) 0) (return (vec4 (float +vox_cell) 0.0 0.0 place))))
	(if (= (logand (>> (blocks-of head) (logior (logand (>> x 2) 1) (logand (>> y 1) 2) (logand z 4))) 1) 0)
		(return (vec4 (* big (float +vox_block)) 0.0 0.0 place)))
	;the int read for the one voxel has all 8 of the 2 by 2 by 2 it is of,
	;the same bits of a byte of each of its two slices
	(defq held (voxels-of rest_at x y z) rows (>> held (<< (logand y 2) 2)) both (logand (logior rows (>> rows (<< 1 +vox_bit_z_at))) +vox_byte))
	(cond
		((= (logand (>> both (logand x 2)) quad) 0) (vec4 (* big 2.0) 0.0 0.0 place))
		((not (bit-of held x y z)) (vec4 big 0.0 0.0 place))
		((clear head rest_at x y z) (vec4 big 0.0 0.0 place))
		(:t (vec4 0.0 big (float (how-of head)) place))))

;one of those by a place, by which it is each way. By a wall the world ends
;at, which the bits of +vox_ends, the last goes on as it is, and none of the
;other side is in it
(defun dist-by :float (:vec3 on :int which)
	(dist-of (if (= which 0) on (floor (held-in on (float +vox_dists) which)))))

;how far off its surface a place is, blended of the eight about it
(defun dist-at :float (:vec3 p :int which)
	(defq q (/ p (float +vox_dist)) i (floor q) f (- q i) out (vec2 0.0))
	(for (k 0 4)
		(defq y (float (logand k 1)) z (float (>> k 1)) much (* (if (= (logand k 1) 0) (- 1.0 (:y f)) (:y f)) (if (= (>> k 1) 0) (- 1.0 (:z f)) (:z f))))
		(setq out (+ out (* much (vec2 (dist-by (+ i (vec3 0.0 y z)) which) (dist-by (+ i (vec3 1.0 y z)) which))))))
	(mix (:x out) (:y out) (:x f)))

;the same in a cell that is split, of its own, that are all in the one place:
;split is where it begins, and where what it keeps is
(defun split-dist-at :float (:vec3 p :vec4 split)
	(defq q (clamp (+ (- p (:xyz split)) 1.0) (vec3 0.0) (vec3 (- (float +vox_split_dists) 1.01))) i (floor q) f (- q i) x (int (:x i)) x_on (+ x 1) out (vec2 0.0)
		from (+ (* (+ (int (:w split)) +vox_split_dists_at) +vox_ints) (* (+ (* (int (:z i)) +vox_split_dists) (int (:y i))) +vox_split_row)))
	(for (k 0 4)
		(defq row (+ from (* (logand k 1) +vox_split_row) (* (>> k 1) (* +vox_split_dists +vox_split_row)))
			much (* (if (= (logand k 1) 0) (- 1.0 (:y f)) (:y f)) (if (= (>> k 1) 0) (- 1.0 (:z f)) (:z f))))
		(setq out (+ out (* much (vec2 (dist-unpack (logand (>> (elem-get pool (+ row (>> x 2))) (* (logand x 3) 8)) +vox_byte))
			(dist-unpack (logand (>> (elem-get pool (+ row (>> x_on 2))) (* (logand x_on 3) 8)) +vox_byte)))))))
	(mix (:x out) (:y out) (:x f)))

;the way out of it there: how fast that goes up each way, by a curve through
;the 27 about it, that has no crease where the eight change as the blend of them has
(defun curve-by :vec3 (:float t)
	(vec3 (* 0.5 (- 0.5 t) (- 0.5 t)) (- 0.75 (* t t)) (* 0.5 (+ 0.5 t) (+ 0.5 t))))

(defun curve-up :vec3 (:float t)
	(vec3 (- t 0.5) (* -2.0 t) (+ t 0.5)))

(defun one-of :float (:vec3 three :int n)
	(if (= n 0) (:x three) (if (= n 1) (:y three) (:z three))))

(defun way-at :vec3 (:vec3 p :int which :vec4 split)
	(defq own (>= (:w split) 0.0) q (if own (- p (:xyz split)) (/ p (float +vox_dist))) i (floor (+ q 0.5)) f (- q i) by_x (curve-by (:x f)) by_y (curve-by (:y f)) by_z (curve-by (:z f))
		up_x (curve-up (:x f)) up_y (curve-up (:y f)) up_z (curve-up (:z f)) out (vec3 0.0 0.0001 0.0))
	(for (k 0 3)
		(for (j 0 3)
			(defq mid (+ i (vec3 0.0 (float (- j 1)) (float (- k 1))))
				row (if own (split-dists-of (int (:w split)) mid) (vec3 (dist-by (- mid (vec3 1.0 0.0 0.0)) which) (dist-by mid which) (dist-by (+ mid (vec3 1.0 0.0 0.0)) which)))
				flat (dot row by_x) by_j (one-of by_y j) by_k (one-of by_z k))
			(setq out (+ out (vec3 (* (dot row up_x) by_j by_k) (* flat (one-of up_y j) by_k) (* flat by_j (one-of up_z k)))))))
	(normalize out))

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

;those of a place on what is faceted: the planes of the eight blocks about it are not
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

;how far off what is smooth a place is, below 0 in it, by how its cell is, the
;bits of +vox_is; and the way out of it with that
;split is where a cell that is split begins, and where what it keeps is, that
;below 0 for no such cell
(defun off-at :float (:vec3 p :int which how :vec4 split)
	(cond
		((/= (logand how +vox_is_faceted) 0) (:w (facet-at p which)))
		((>= (:w split) 0.0) (split-dist-at p split))
		(:t (dist-at p which))))

(defun smooth-at :vec4 (:vec3 p :int which how :vec4 split)
	(if (= (logand how +vox_is_faceted) 0) (vec4 (way-at p which split) (off-at p which how split)) (facet-at p which)))

;how far under what is round a way goes before it is met, voxels: a floor that
;ends where a round cell begins is the one place for both, and is the floor's
(defconst skin -0.02)

;how far off a ray meets a voxel, and which face it came in by, a +vox_face:
;if it began in one that is by, the wall of the world it came in at, where a
;thing that goes on past that is cut, or none if it began within; how many steps it took; and 1 if it met one.
;If fine, one of a cell that is smooth is met where the surface that goes
;through it is, not at its face, and is gone through if that is missed: the
;face is then within, and the place is in the voxel, but for a face of what is
;faceted that is that of the voxel. which is the ways the
;world ends, the bits of +vox_ends. For so far as near cells that are split are
;gone into, and past that they are as any other. One met in one of those says 2 and not 1.
;Where it is is kept by voxels half as big, as all is a whole number of those
(defun march :vec4 (:vec3 from way :float far :bool fine :float by :int which :float near)
	(defq d (no-zero way slight)
		start (* from (float +vox_split)) inv (/ (vec3 1.0) (* d (float +vox_split)))
		on (walls-on d) split (vec4 0.0 0.0 0.0 -1.0)
		v (floor start) gone 0.0 face by last 0.0 came by cut (not (is-kind by +vox_face_none)) inside (and fine (not cut)) how 0
		;a way that is not 1 long goes as many voxels in 1 as it is long
		leave (/ leaving (length way)))
	(for (i 0 steps_most)
		(defq room (room-at (logand (int (:x v)) +vox_split_low) (logand (int (:y v)) +vox_split_low) (logand (int (:z v)) +vox_split_low) (< gone near)) s (:x room) side (:y room))
		(defq full (= s 0.0))
		(when full
			(if fine (setq how (int (:z room))))
			(if (= (logand how +vox_is_smooth) 0)
				(return (vec4 gone face (float i) (if (< (:w room) 0.0) 1.0 2.0))))
			(setq split (vec4 (* (floor (/ v (float (* +vox_split +vox_cell)))) (float +vox_cell)) (:w room)))
			(if (and cut (= gone 0.0) (< (off-at from which how split) skin))
				(return (vec4 0.0 by (float i) (if (< (:w room) 0.0) 1.0 2.0))))
			(setq s side side 0.0 last gone came face))
		(if (or (not full) (> gone leave)) (setq inside :nil))
		(defq lo (- (* (floor (/ v s)) s) side) wide (+ s side side) walls (* (- (+ lo (* on wide)) start) inv))
		(cond
			((and (<= (:x walls) (:y walls)) (<= (:x walls) (:z walls))) (setq gone (:x walls) face (float +vox_face_x)))
			((<= (:y walls) (:z walls)) (setq gone (:y walls) face (float +vox_face_y)))
			(:t (setq gone (:z walls) face (float +vox_face_z))))
		(when (and full (not inside))
			;most are missed, so where it goes out is asked first
			(defq b (off-at (+ from (* d gone)) which how split))
			(when (<= b (if (= (logand how +vox_is_faceted) 0) skin 0.0))
				(defq a (off-at (+ from (* d last)) which how split))
				;what is flat and square is the face of the voxel itself
				(if (and (<= a 0.0) (/= (logand how +vox_is_faceted) 0) (not (is-kind came +vox_face_none)))
					(return (vec4 last came (float i) (if (< (:w room) 0.0) 1.0 2.0))))
				(return (vec4 (clamp (if (<= a 0.0) last (mix last gone (/ a (- a b)))) (+ last hair) (max (+ last hair) (- gone hair))) (float +vox_face_within) (float i) (if (< (:w room) 0.0) 1.0 2.0)))))
		(if (>= gone far) (return (vec4 far (float +vox_face_none) (float i) 0.0)))
		(setq v (clamp (floor (+ start (* d (float +vox_split) gone))) lo (+ lo (vec3 (- wide 1.0)))))
		(cond
			((is-kind face +vox_face_x) (setq (:x v) (if (> (:x on) 0.5) (+ (:x lo) wide) (- (:x lo) 1.0))))
			((is-kind face +vox_face_y) (setq (:y v) (if (> (:y on) 0.5) (+ (:y lo) wide) (- (:y lo) 1.0))))
			(:t (setq (:z v) (if (> (:z on) 0.5) (+ (:z lo) wide) (- (:z lo) 1.0))))))
	(vec4 far (float +vox_face_none) (float steps_most) 0.0))
