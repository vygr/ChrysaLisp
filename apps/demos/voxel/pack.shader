;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the tree of a world made of its grids, ./tree.shader, a kernel run
; for each cell: its two ints, and what is kept of it put in the pool.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./place.shader")

(defbuffer cells :int :read)
(defbuffer voxels :int :read)
(defbuffer inks :int :read)
(defbuffer tree :int :write)
(defbuffer pool :int :write)

(defun main :void (:int i)
	(defq mark (elem-get marks i) from (cell-from i) place 0 to 0)
	;what one that is split keeps, and where, is ./split_links.shader's
	(if (/= (logand mark +vox_mark_split) 0) (setq mark 0))
	(elem-set tree (* i 2) (elem-get cells i))
	(when (/= (logand mark +vox_mark_kept) 0)
		(setq place (place-of i) to (* place +vox_ints)))
	(elem-set tree (+ (* i 2) 1) (logior place (* (logand mark +vox_mark_kept) +vox_has_voxels)))
	(when (/= (logand mark +vox_mark_voxels) 0)
		(for (n 0 +vox_ints) (elem-set pool (+ to n) (elem-get voxels (+ from (int-on n)))))
		(setq to (+ to +vox_ints)))
	(if (/= (logand mark +vox_mark_inks) 0)
		(for (n 0 +vox_ints) (elem-set pool (+ to n) (elem-get inks (+ from (int-on n)))))))
