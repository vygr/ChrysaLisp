;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what the kernels and the frame's shader both ask of the numbers
; of ./names.inc: where a cell and a voxel are in their pictures, where a
; ray leaves a world that ends, and where a lamp is, its size and shape
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

;a way with no part of it 0, that a wall across it is never quite come to,
;and which wall of a box it goes to each way, 0 the lower and 1 the upper
(defun no-zero :vec3 (:vec3 way :float least)
	(vec3 (if (< (abs (:x way)) least) least (:x way)) (if (< (abs (:y way)) least) least (:y way)) (if (< (abs (:z way)) least) least (:z way))))

(defun walls-on :vec3 (:vec3 way)
	(vec3 (if (> (:x way) 0.0) 1.0 0.0) (if (> (:y way) 0.0) 1.0 0.0) (if (> (:z way) 0.0) 1.0 0.0)))

;how far a ray from a place in the cube goes till it is out of it by a wall
;that the world ends at, which the bits of +vox_ends. By no other it ever is
(defconst no_wall 1000000.0)

(defun way-out :float (:vec3 from way :float side :int which)
	(defq d (no-zero way 0.0001)
		t (max (/ (- from) d) (/ (- side from) d)))
	(max 0.0 (min (if (/= (logand which +vox_ends_x) 0) (:x t) no_wall)
		(min (if (/= (logand which +vox_ends_y) 0) (:y t) no_wall) (if (/= (logand which +vox_ends_z) 0) (:z t) no_wall)))))

;how far a ray from out of a world goes till it is in it, and by which wall,
;a +vox_face: 0 and none if it begins in it. One that misses the world is
;out of it, (way-out), no further on
(defun way-in :vec2 (:vec3 from way :float side :int which)
	(defq d (no-zero way 0.0001)
		t (min (/ (- from) d) (/ (- side from) d)) in 0.0 face (float +vox_face_none))
	(if (and (/= (logand which +vox_ends_x) 0) (> (:x t) in)) (setq in (:x t) face (float +vox_face_x)))
	(if (and (/= (logand which +vox_ends_y) 0) (> (:y t) in)) (setq in (:y t) face (float +vox_face_y)))
	(if (and (/= (logand which +vox_ends_z) 0) (> (:z t) in)) (setq in (:z t) face (float +vox_face_z)))
	(vec2 in face))

;is a place out of a world, by a wall it ends at
(defun out-of :bool (:vec3 at :float side :int which)
	(defq off (max (- at) (- at (vec3 (- side 0.0001)))))
	(or (and (/= (logand which +vox_ends_x) 0) (> (:x off) 0.0)) (and (/= (logand which +vox_ends_y) 0) (> (:y off) 0.0))
		(and (/= (logand which +vox_ends_z) 0) (> (:z off) 0.0))))

;a place on a wall of a world, or a little out of it, held to be in it
(defun held-in :vec3 (:vec3 at :float side :int which)
	(defq to (clamp at (vec3 0.0) (vec3 (- side 0.002))))
	(vec3 (if (/= (logand which +vox_ends_x) 0) (:x to) (:x at)) (if (/= (logand which +vox_ends_y) 0) (:y to) (:y at))
		(if (/= (logand which +vox_ends_z) 0) (:z to) (:z at))))

;the middle of the first voxel of an int, by how far across the picture of
;the voxels it is and down it, and how far on from that one of its bits is
(defun int-at :vec3 (:int u v)
	(defq cu (>> u +vox_px_bits) cv (>> v +vox_px_bits) n (logior (logand u +vox_px_low) (<< (logand v +vox_px_low) +vox_px_bits))
		cz (logior (/ cu +vox_cells) (<< (/ cv +vox_cells) +vox_slices_bits)))
	(+ (vec3 (float (+ (* (logand cu +vox_cells_low) +vox_cell) (* (logand (>> n 1) 1) +vox_block)))
		(float (+ (* (logand cv +vox_cells_low) +vox_cell) (* (logand (>> n 2) 1) +vox_block)))
		(float (+ (* cz +vox_cell) (* (logand (>> n 3) 1) +vox_block) (* (logand n 1) 2)))) 0.5))

(defun bit-in :vec3 (:int b)
	(vec3 (float (logand b +vox_px_low)) (float (logand (>> b +vox_bit_y_at) +vox_px_low)) (float (>> b +vox_bit_z_at))))

;a cell, by its number each way, how far across the picture and down it
(defun cell-across :int (:int cx cz)
	(+ cx (* (logand cz +vox_slices_low) +vox_cells)))

(defun cell-down :int (:int cy cz)
	(+ cy (* (>> cz +vox_slices_bits) +vox_cells)))

;where in its room a lamp hangs, how big round it is, and is it a lantern
(defun lamp-hung :vec3 (:int lamp)
	(vec3 (float (logand lamp +vox_lamp_place)) (float (logand (>> lamp +vox_lamp_y_at) +vox_lamp_place)) (float (logand (>> lamp +vox_lamp_z_at) +vox_lamp_place))))

(defun lamp-size :float (:int lamp)
	(float (if (/= (logand lamp +vox_lamp_small) 0) +vox_lamp_least +vox_lamp_big)))

(defun lamp-box :bool (:int lamp)
	(/= (logand lamp +vox_lamp_box) 0))

;half of one that is a box each way: a lantern, or a panel
(defun lamp-half :vec3 (:int lamp)
	(* (float +vox_cell) (if (/= (logand lamp +vox_lamp_flat) 0) (vec3 1.0 0.5 1.0) (vec3 0.5 1.0 0.5))))

;how far a place is out of a lamp, from its middle, below 0 in it
(defun lamp-from :float (:vec3 to :int lamp)
	(if (lamp-box lamp)
		(progn
			(defq over (- (abs to) (lamp-half lamp)))
			(return (max (:x over) (max (:y over) (:z over))))))
	(- (length to) (lamp-size lamp)))

;how far its middle is from its outside, a way: as long as that is, how many
;times it
(defun lamp-edge :float (:vec3 way :int lamp)
	(if (lamp-box lamp)
		(progn
			(defq over (/ (lamp-half lamp) (max (abs way) (vec3 0.0001))))
			(return (min (:x over) (min (:y over) (:z over))))))
	(/ (lamp-size lamp) (length way)))
