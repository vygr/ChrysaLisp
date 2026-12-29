;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, where a cell is in the picture of the cells, ./names.inc
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

;the middle of the first voxel of an int, by how far across the picture of
;the voxels it is and down it, and how far on from that one of its bits is
(defun int-at :vec3 (:int u v)
	(defq cu (>> u 2) cv (>> v 2) n (logior (logand u 3) (<< (logand v 3) 2))
		cz (logior (/ cu +vox_cells) (<< (/ cv +vox_cells) +vox_slices_bits)))
	(+ (vec3 (float (+ (* (logand cu +vox_cells_low) +vox_cell) (* (logand (>> n 1) 1) +vox_block)))
		(float (+ (* (logand cv +vox_cells_low) +vox_cell) (* (logand (>> n 2) 1) +vox_block)))
		(float (+ (* cz +vox_cell) (* (logand (>> n 3) 1) +vox_block) (* (logand n 1) 2)))) 0.5))

(defun bit-in :vec3 (:int b)
	(vec3 (float (logand b 3)) (float (logand (>> b 2) 3)) (float (>> b 4))))

;a cell, by its number each way, how far across the picture and down it
(defun cell-across :int (:int cx cz)
	(+ cx (* (logand cz +vox_slices_low) +vox_cells)))

(defun cell-down :int (:int cy cz)
	(+ cy (* (>> cz +vox_slices_bits) +vox_cells)))
