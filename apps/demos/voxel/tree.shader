;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the world as a ray reads it: a tree, ./pack.shader. The top of it is
; two ints to a cell, its attributes and where the rest of it is, and the rest is
; in the pool, only what can not be told without it: the voxels of a cell that is in
; part full, and which of its two inks each is. All else costs its two ints. A
; cell that is split has a block in the pool, ./names.inc, its own voxels first,
; and then eight cells of voxels half as big and how far off its surface is there.
;
; How far off its surface a place is is apart, by pieces of 2 cells each way,
; ./pack_dists.shader, as eight at once are blended, across cells: a table that
; is small says where each piece is, and those that nothing asks of are all
; the one. The leans of what is faceted are kept so too, ./pack_leans.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")
(import "./lean.shader")
(import "./dist.shader")

(defbuffer tree :int :read)
(defbuffer pool :int :read)
(defbuffer dist_table :int :read)
(defbuffer dist_pool :int :read)
(defbuffer lean_table :int :read)
(defbuffer lean_pool :int :read)

;the parts of a cell's int: its paper, which of its blocks have any, how it
;is and its ink; and the room about one with nothing in it is its paper
(defun paper-of :int (:int head)
	(logand head +vox_byte))

(defun blocks-of :int (:int head)
	(logand (>> head +vox_blocks_at) +vox_byte))

(defun how-of :int (:int head)
	(logand (>> head +vox_is_at) +vox_byte))

(defun ink-of :int (:int head)
	(logand (>> head +vox_ink_at) +vox_byte))

;where the two ints of the cell a voxel is in are, and the first of them
(defun cell-of :int (:int x y z)
	(* 2 (cell-index (>> x +vox_cell_bits) (>> y +vox_cell_bits) (>> z +vox_cell_bits))))

(defun head-of :int (:int x y z)
	(elem-get tree (cell-of x y z)))

;which of its cell's ints a voxel is in, and is its bit of that set
(defun which-int :int (:int x y z)
	(logior (logand (>> z 1) 1) (logand (>> x 1) 2) (logand y 4) (<< (logand z 4) 1)))

(defun bit-of :bool (:int held x y z)
	(/= (logand (>> held (logior (logand x +vox_px_low) (<< (logand y +vox_px_low) +vox_bit_y_at) (<< (logand z 1) +vox_bit_z_at))) 1) 0))

;the voxels about one, 32 of them, of a cell that has any, by where the rest of
;it is: all of them if none are kept; and which of them are of its ink, none if
;it is of one colour
(defun voxels-of :int (:int rest_at x y z)
	(if (= (logand rest_at +vox_has_voxels) 0) (return -1))
	(elem-get pool (+ (* (logand rest_at +vox_place_low) +vox_ints) (which-int x y z))))

(defun inks-of :int (:int rest_at x y z)
	(if (= (logand rest_at +vox_has_inks) 0) (return 0))
	(elem-get pool (+ (* (+ (logand rest_at +vox_place_low) (if (/= (logand rest_at +vox_has_voxels) 0) 1 0)) +vox_ints) (which-int x y z))))

;where the two ints of the one of the eight in a cell that is split are, by where
;what the cell keeps is and a voxel half as big, in the cube
(defun child-of :int (:int rest_at x y z)
	(+ (* (+ (logand rest_at +vox_place_low) +vox_split_cells) +vox_ints)
		(* 2 (logior (logand (>> x +vox_cell_bits) 1) (<< (logand (>> y +vox_cell_bits) 1) 1) (<< (logand (>> z +vox_cell_bits) 1) 2)))))

;how far off its surface a place in a cell that is split is, one of its own and
;those before and after it across, by where what it keeps is and which it is
;from the cell's first corner; what is past those is as the last of them
(defun split-dists-of :vec3 (:int place :vec3 on)
	(defq at (clamp (+ on 1.0) (vec3 0.0) (vec3 (float (- +vox_split_dists 1)))) x (int (:x at)) before (- x (if (> x 0) 1 0)) after (+ x (if (< x (- +vox_split_dists 1)) 1 0))
		row (+ (* (+ place +vox_split_dists_at) +vox_ints) (* (+ (* (int (:z at)) +vox_split_dists) (int (:y at))) +vox_split_row)))
	(vec3 (dist-unpack (logand (>> (elem-get pool (+ row (>> before 2))) (* (logand before 3) 8)) +vox_byte))
		(dist-unpack (logand (>> (elem-get pool (+ row (>> x 2))) (* (logand x 3) 8)) +vox_byte))
		(dist-unpack (logand (>> (elem-get pool (+ row (>> after 2))) (* (logand after 3) 8)) +vox_byte))))

;how far off its surface a place is, one of those kept, by which it is each
;way, the cube going round
(defun dist-of :float (:vec3 on)
	(defq x (logand (int (:x on)) +vox_dists_low) y (logand (int (:y on)) +vox_dists_low) z (logand (int (:z on)) +vox_dists_low)
		place (elem-get dist_table (piece-index (>> x +vox_dist_piece_bits) (>> y +vox_dist_piece_bits) (>> z +vox_dist_piece_bits)))
		four (elem-get dist_pool (+ (* place +vox_dist_ints)
			(logior (logand (>> x 2) 1) (<< (logand y +vox_dist_piece_low) 1) (<< (logand z +vox_dist_piece_low) 4)))))
	;none is kept where no surface is near: what has nothing in it is as far off as can be, and the rest deep in
	(if (and (= place 0) (= (blocks-of (elem-get tree (cell-of (* x +vox_dist) (* y +vox_dist) (* z +vox_dist)))) 0)) (return (float +vox_off_most)))
	(dist-unpack (logand (>> four (* (logand x 3) 8)) +vox_byte)))

;the way out of a block, the cube going round, and how far off a surface its
;middle is
(defun lean-of :vec4 (:vec3 b)
	(defq x (logand (int (:x b)) +vox_blocks_low) y (logand (int (:y b)) +vox_blocks_low) z (logand (int (:z b)) +vox_blocks_low))
	(lean-unpack (elem-get lean_pool (+ (* (elem-get lean_table (piece-index (>> x +vox_piece_bits) (>> y +vox_piece_bits) (>> z +vox_piece_bits))) +vox_piece_ints)
		(lean-in-piece x y z)))))
