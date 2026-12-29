;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, which cells a ray can come to the smooth surface of, a kernel: those
; that are smooth, with something in them, and not full with only full ones
; about them. But for the cube's outside, which a world cut out is seen by.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer marks :int :read)
(defbuffer seen :int :write)

;is the cell so many on full, the cube going round
(defun full-on :bool (:int cx cy cz dx dy dz)
	(/= (logand (elem-get marks (cell-index (logand (+ cx dx) +vox_cells_low) (logand (+ cy dy) +vox_cells_low) (logand (+ cz dz) +vox_cells_low))) +vox_mark_full) 0))

(defun main :void (:int i)
	(defq at (cell-at-index i) cx (int (:x at)) cy (int (:y at)) cz (int (:z at)) mark (elem-get marks i))
	(when (/= (logand mark +vox_mark_smooth) 0)
		(defq shut (and (/= (logand mark +vox_mark_full) 0) (> cx 0) (> cy 0) (> cz 0) (< cx +vox_cells_low) (< cy +vox_cells_low) (< cz +vox_cells_low)))
		(if shut
			(for (z -1 2)
				(for (y -1 2)
					(for (x -1 2)
						(if (not (full-on cx cy cz x y z)) (setq shut :nil))))))
		(if (not shut) (setq mark (logior mark +vox_mark_seen))))
	(elem-set seen i mark))
