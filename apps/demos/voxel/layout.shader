;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, where a cell is in the picture of the cells, ./names.inc
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

;how far a ray from a place in the cube goes till it is out of it by a wall
;that the world ends at, which the bits of +vox_ends. By no other it ever is
(defconst no_wall 1000000.0)

(defun way-out :float (:vec3 from way :float side :int which)
	(defq d (vec3 (if (< (abs (:x way)) 0.0001) 0.0001 (:x way)) (if (< (abs (:y way)) 0.0001) 0.0001 (:y way)) (if (< (abs (:z way)) 0.0001) 0.0001 (:z way)))
		t (max (/ (- from) d) (/ (- side from) d)))
	(max 0.0 (min (if (/= (logand which +vox_ends_x) 0) (:x t) no_wall)
		(min (if (/= (logand which +vox_ends_y) 0) (:y t) no_wall) (if (/= (logand which +vox_ends_z) 0) (:z t) no_wall)))))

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

;how big round a lamp is, by the lowest byte of its int
(defun lamp-size :float (:int low)
	(float (if (/= (logand low +vox_lamp_small) 0) +vox_lamp_least +vox_lamp_big)))
