;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what is solid of a world to what moves in it, a kernel: a bit to
; each +vox_solid voxels each way, 32 along x to an int, then the rows of y
; and then those of z. What is smooth keeps the voxels its surface goes by as
; well as those in it, so of that a bit is by the surface: is its middle in.
; What is seen through, none of anything and glass, is not.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")

(defbuffer cells :int :read)
(defbuffer voxels :int :read)
(defbuffer inks :int :read)
(defbuffer lamps :int :read)
;1 for each colour that is gone through
(defbuffer opens :int :read)
(defbuffer solids :int :write)

(definput :int scene)

(defconst along_cell (/ +vox_cell +vox_solid) cells_along (/ (* +vox_int_bits +vox_solid) +vox_cell))

;is one of them solid, by its first voxel, the cell of that and what its two
;colours are, 1 for one that is gone through
(defun is-solid :bool (:int x y z cell paper ink :bool smooth)
	(defq on (+ (cell-from cell) (int-on (logior (logand (>> z 1) 1) (logand (>> x 1) 2) (logand y 4) (<< (logand z 4) 1))))
		bit (<< 1 (+ (logand x +vox_px_low) (<< (logand y +vox_px_low) +vox_bit_y_at) (<< (logand z 1) +vox_bit_z_at))))
	(if (= (logand (elem-get voxels on) bit) 0) (return :nil))
	(if (/= (if (/= (logand (elem-get inks on) bit) 0) ink paper) 0) (return :nil))
	(if (not smooth) (return :t))
	(defq mid (+ (vec3 (float x) (float y) (float z)) (* 0.5 (float +vox_solid))))
	(< (world-off mid scene (elem-get lamps (lamp-index mid))) 0.0))

(defun main :void (:int i)
	(defq x (* (logand i (- +vox_solid_wide 1)) +vox_int_bits +vox_solid) y (* (logand (/ i +vox_solid_wide) (- +vox_solids 1)) +vox_solid)
		z (* (/ i (* +vox_solid_wide +vox_solids)) +vox_solid) out 0)
	;the cells along it, then what is in each that has any that is not gone through
	(for (c 0 cells_along)
		(defq cx (+ x (* c +vox_cell)) cell (cell-index (>> cx +vox_cell_bits) (>> y +vox_cell_bits) (>> z +vox_cell_bits)) head (elem-get cells cell)
			paper (elem-get opens (logand head +vox_byte)) ink (elem-get opens (logand (>> head +vox_ink_at) +vox_byte)))
		(when (and (/= (logand (>> head +vox_blocks_at) +vox_byte) 0) (< (+ paper ink) 2))
			(for (b 0 along_cell)
				(if (is-solid (+ cx (* b +vox_solid)) y z cell paper ink (/= (logand (>> head +vox_is_at) +vox_is_smooth) 0))
					(setq out (logior out (<< 1 (+ (* c along_cell) b))))))))
	(elem-set solids i out))
