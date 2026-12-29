;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the attribute of each cell, a kernel: its paper in the lowest
; byte, in the next a bit for each of its blocks that has any, then how it
; is, the bits of +vox_is, and its ink. All of it is 0 if nothing is there.
; The two are what most of its voxels are of.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")

(defbuffer voxels :int :read)
(defbuffer lamps :int :read)
(defbuffer cells :int :write)

(definput :int scene)

;how far off the middle of a cell the surface in it may be, voxels, half of the
;way across it from corner to corner and what is fat
(defconst split_reach 8.0)

(defun main :void (:int i)
	(defq u (logand i +vox_cells_wide_low) v (>> i +vox_cells_wide_bits)
		from (+ (* v +vox_px +vox_wide) (* u +vox_px)) blocks 0)
	(for (n 0 +vox_ints)
		(if (/= (elem-get voxels (+ from (logand n +vox_px_low) (* (>> n +vox_px_bits) +vox_wide))) 0)
			(setq blocks (logior blocks (<< 1 (>> n 1))))))
	;the two there are most of: one counts up for its own, and what is of
	;neither counts both down, and takes the place of one that has none left
	(defq paper -1 ink -1 papers 0 inks 0 low (int-at (* u +vox_px) (* v +vox_px)) lamp (elem-get lamps (lamp-index low)) how (cell-how low scene lamp))
	;one that is to be split is only if there is a surface in it, and then it is
	;not empty, as what is thin may be there only in the half as big
	(when (/= (logand how +vox_is_split) 0)
		(defq mid (+ low (* 0.5 (- (float +vox_cell) 1.0))))
		(if (> (abs (far-off mid scene lamp 1.0 (- 0.0 any_far) any_far)) split_reach) (setq how (- how +vox_is_split)))
		(if (and (= blocks 0) (/= (logand how +vox_is_split) 0)) (setq blocks +vox_byte paper (stuff-at mid scene lamp how (float +vox_cell)))))
	(when (= blocks 0)
		(elem-set cells i 0)
		(return))
	(for (n 0 +vox_ints)
		(defq has (elem-get voxels (+ from (logand n +vox_px_low) (* (>> n +vox_px_bits) +vox_wide)))
			at (int-at (+ (* u +vox_px) (logand n +vox_px_low)) (+ (* v +vox_px) (>> n +vox_px_bits))))
		(if (/= has 0)
			(for (b 0 +vox_int_bits)
				(when (/= (logand (>> has b) 1) 0)
					(defq of (stuff-at (+ at (bit-in b)) scene lamp how 1.0))
					(cond
						((= of paper) (setq papers (+ papers 1)))
						((= of ink) (setq inks (+ inks 1)))
						((= papers 0) (setq paper of papers 1))
						((= inks 0) (setq ink of inks 1))
						(:t (setq papers (- papers 1) inks (- inks 1))))))))
	(if (< ink 0) (setq ink paper))
	(elem-set cells i (logior paper (<< blocks +vox_blocks_at)
		(<< how +vox_is_at)
		(<< ink +vox_ink_at))))
