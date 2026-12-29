;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how much room there is about each empty cell, a kernel, run once
; along each way, a +vox_axis: how many cells off the nearest with
; anything in it is, the most of the three ways it is off, so all nearer are
; empty and a ray goes through the lot at once. The last run gives the cells
; themselves, each as it was if it has anything, and if not its room in the
; lowest byte. The cube goes round, so its edges are no wall.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer cells :int :read)
(defbuffer from :int :read)
(defbuffer rooms :int :write)

(definput :int axis)

;the room so far of the cell so many on, any way
(defun room-of :int (:int cx cy cz n)
	(defq x cx y cy z cz)
	(cond
		((= axis +vox_axis_x) (setq x (logand (+ cx n) +vox_cells_low)))
		((= axis +vox_axis_y) (setq y (logand (+ cy n) +vox_cells_low)))
		(:t (setq z (logand (+ cz n) +vox_cells_low))))
	(defq was (elem-get from (+ (* (cell-down y z) +vox_cells_wide) (cell-across x z))))
	;the first run is of the cells, nothing off if there is anything
	(if (= axis +vox_axis_x) (if (= was 0) +vox_room_most 0) was))

(defun main :void (:int i)
	(defq u (logand i +vox_cells_wide_low) v (>> i +vox_cells_wide_bits) cx (logand u +vox_cells_low) cy (logand v +vox_cells_low)
		cz (logior (/ u +vox_cells) (<< (/ v +vox_cells) +vox_slices_bits)) room +vox_room_most)
	(for (n 0 +vox_room_most)
		(defq on (room-of cx cy cz n) back (room-of cx cy cz (- n)) near (if (< on back) on back))
		(if (< near n) (setq near n))
		(if (< near room) (setq room near)))
	(when (= axis +vox_axis_z)
		(defq cell (elem-get cells i))
		(if (/= cell 0) (setq room cell)))
	(elem-set rooms i room))
