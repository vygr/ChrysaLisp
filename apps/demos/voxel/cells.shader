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

(defun main :void (:int i)
	(defq u (logand i +vox_cells_wide_low) v (>> i +vox_cells_wide_bits)
		from (+ (* v 4 +vox_wide) (* u 4)) blocks 0)
	(for (n 0 +vox_ints)
		(if (/= (elem-get voxels (+ from (logand n 3) (* (>> n 2) +vox_wide))) 0)
			(setq blocks (logior blocks (<< 1 (>> n 1))))))
	(when (= blocks 0)
		(elem-set cells i 0)
		(return))
	;the two there are most of: one counts up for its own, and what is of
	;neither counts both down, and takes the place of one that has none left
	(defq paper -1 ink -1 papers 0 inks 0 low (int-at (* u 4) (* v 4)) lamp (elem-get lamps (lamp-index low)))
	(for (n 0 +vox_ints)
		(defq has (elem-get voxels (+ from (logand n 3) (* (>> n 2) +vox_wide)))
			at (int-at (+ (* u 4) (logand n 3)) (+ (* v 4) (>> n 2))))
		(if (/= has 0)
			(for (b 0 32)
				(when (/= (logand (>> has b) 1) 0)
					(defq of (world-of (+ at (bit-in b)) scene lamp))
					(cond
						((= of paper) (setq papers (+ papers 1)))
						((= of ink) (setq inks (+ inks 1)))
						((= papers 0) (setq paper of papers 1))
						((= inks 0) (setq ink of inks 1))
						(:t (setq papers (- papers 1) inks (- inks 1))))))))
	(if (< ink 0) (setq ink paper))
	(elem-set cells i (logior paper (<< blocks +vox_blocks_at)
		(<< (if (and (< (lamp-off (+ low 3.5) lamp) (float +vox_cell)) (> (field (+ low 3.5) scene) 0.0)) +vox_is_smooth (manner low scene)) +vox_is_at)
		(<< ink +vox_ink_at))))
