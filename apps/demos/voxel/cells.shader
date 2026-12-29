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

;from the middle of a cell's first voxel to the middle of it
(defconst cell_mid (* 0.5 (- (float +vox_cell) 1.0)))

(defun main :void (:int i)
	(defq u (logand i +vox_cells_wide_low) v (>> i +vox_cells_wide_bits)
		from (+ (* v +vox_px +vox_wide) (* u +vox_px)) blocks 0)
	(for (n 0 +vox_ints)
		(if (/= (elem-get voxels (+ from (logand n +vox_px_low) (* (>> n +vox_px_bits) +vox_wide))) 0)
			(setq blocks (logior blocks (<< 1 (>> n 1))))))
	(when (= blocks 0)
		(elem-set cells i 0)
		(return))
	;the two there are most of: one counts up for its own, and what is of
	;neither counts both down, and takes the place of one that has none left
	(defq paper -1 ink -1 papers 0 inks 0 low (int-at (* u +vox_px) (* v +vox_px)) lamp (elem-get lamps (lamp-index low)))
	(for (n 0 +vox_ints)
		(defq has (elem-get voxels (+ from (logand n +vox_px_low) (* (>> n +vox_px_bits) +vox_wide)))
			at (int-at (+ (* u +vox_px) (logand n +vox_px_low)) (+ (* v +vox_px) (>> n +vox_px_bits))))
		(if (/= has 0)
			(for (b 0 +vox_int_bits)
				(when (/= (logand (>> has b) 1) 0)
					(defq of (world-of (+ at (bit-in b)) scene lamp))
					(cond
						((= of paper) (setq papers (+ papers 1)))
						((= of ink) (setq inks (+ inks 1)))
						((= papers 0) (setq paper of papers 1))
						((= inks 0) (setq ink of inks 1))
						(:t (setq papers (- papers 1) inks (- inks 1))))))))
	(if (< ink 0) (setq ink paper))
	;it is the lamp's if that is by it, and nearer than what the lamp hangs from
	(defq mid_off (field (+ low cell_mid) scene) mid_lamp (lamp-off (+ low cell_mid) lamp))
	(elem-set cells i (logior paper (<< blocks +vox_blocks_at)
		(<< (if (and (> mid_off 0.0) (< mid_lamp (min mid_off (float +vox_cell)))) (if (lamp-box lamp) 0 +vox_is_smooth) (manner low scene)) +vox_is_at)
		(<< ink +vox_ink_at))))
