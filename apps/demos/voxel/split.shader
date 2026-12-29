;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a cell that is split, ./names.inc, a kernel run for each of the eight
; that are in it: its two ints, as those of a cell of the tree, its voxels, half
; as big, and its inks, by the field, ./field.shader, as ./carve.shader and
; ./cells.shader make those of the rest. The first of the eight puts the cell's
; own voxels there too.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")

(defbuffer splits :int :read)
(defbuffer voxels :int :read)
(defbuffer inks :int :read)
(defbuffer lamps :int :read)
(defbuffer pool :int :write)

;where in the pool the first of them goes
(definput :int scene begin)

(defconst half 0.5)

(defun main :void (:int i)
	(defq cell (elem-get splits (>> i 3)) c (logand i 7) place (+ begin (* (>> i 3) +vox_split_units))
		low (+ (* (cell-at-index cell) (float +vox_cell)) (* (vec3 (float (logand c 1)) (float (logand (>> c 1) 1)) (float (>> c 2))) (float +vox_block)))
		;how it is, by its own middle, that a cell is asked for by where it begins
		lamp (elem-get lamps (lamp-index low)) how (logand (cell-how (+ low (* -0.5 (float +vox_block)) half) scene lamp) +vox_is_cut)
		own (+ place +vox_split_first (* c 2)) to (* own +vox_ints) blocks 0 paper -1 ink -1 papers 0 ink_count 0)
	(when (= c 0)
		(defq from (cell-from cell))
		(for (n 0 +vox_ints)
			(elem-set pool (+ (* place +vox_ints) n) (elem-get voxels (+ from (int-on n))))
			(elem-set pool (+ (* (+ place 1) +vox_ints) n) (elem-get inks (+ from (int-on n))))))
	(for (n 0 +vox_ints)
		(defq at (+ low (* half (+ (int-in-cell n) 0.5))) held 0)
		(for (b 0 +vox_int_bits)
			(defq on (+ at (* half (bit-in b))))
			(when (there-at on scene lamp how half)
				(setq held (logior held (<< 1 b)))
				(defq of (stuff-at on scene lamp how half))
				(cond
					((= of paper) (setq papers (+ papers 1)))
					((= of ink) (setq ink_count (+ ink_count 1)))
					((= papers 0) (setq paper of papers 1))
					((= ink_count 0) (setq ink of ink_count 1))
					(:t (setq papers (- papers 1) ink_count (- ink_count 1))))))
		(if (/= held 0) (setq blocks (logior blocks (<< 1 (>> n 1)))))
		(elem-set pool (+ to n) held))
	(if (< ink 0) (setq ink paper))
	(if (and (/= blocks 0) (/= ink paper))
		(for (n 0 +vox_ints)
			(defq at (+ low (* half (+ (int-in-cell n) 0.5))) held 0)
			(for (b 0 +vox_int_bits)
				(if (= (stuff-at (+ at (* half (bit-in b))) scene lamp how half) ink) (setq held (logior held (<< 1 b)))))
			(elem-set pool (+ to +vox_ints n) held)))
	(defq head_at (+ (* (+ place +vox_split_cells) +vox_ints) (* c 2)))
	(elem-set pool head_at (if (= blocks 0) 0 (logior paper (<< blocks +vox_blocks_at) (<< how +vox_is_at) (<< ink +vox_ink_at))))
	(elem-set pool (+ head_at 1) (logior own +vox_has_voxels (if (= ink paper) 0 +vox_has_inks))))
