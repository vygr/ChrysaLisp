;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what of each cell the tree of a world has to keep, ./tree.shader, a
; kernel: the bits of +vox_mark. Voxels are kept of a cell in part full, one
; full or empty being that all through, and inks of one of two colours.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer cells :int :read)
(defbuffer voxels :int :read)
(defbuffer marks :int :write)

(defun main :void (:int i)
	(defq head (elem-get cells i) from (cell-from i) full :t out 0)
	(for (n 0 +vox_ints)
		(if (/= (elem-get voxels (+ from (int-on n))) -1) (setq full :nil)))
	(when (/= (logand (>> head +vox_blocks_at) +vox_byte) 0)
		(setq out (if full +vox_mark_full +vox_mark_voxels))
		(if (/= (logand head +vox_byte) (logand (>> head +vox_ink_at) +vox_byte)) (setq out (logior out +vox_mark_inks)))
		(if (/= (logand (>> head +vox_is_at) +vox_is_smooth) 0) (setq out (logior out +vox_mark_smooth)))
		(if (/= (logand (>> head +vox_is_at) +vox_is_faceted) 0) (setq out (logior out +vox_mark_faceted)))
		(if (/= (logand (>> head +vox_is_at) +vox_is_split) 0) (setq out (logior out +vox_mark_split))))
	(elem-set marks i out))
