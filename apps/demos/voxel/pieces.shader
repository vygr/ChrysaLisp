;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, which pieces a world keeps, ./tree.shader, a kernel: 1 for one that
; a place on a surface that is seen, ./seen.shader, can ask. How far off a
; surface is is asked as far from there as (open-over) of ./lit.shader looks, and what
; is blended there, and the leans, of what is faceted, only by the place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer seen :int :read)
(defbuffer pieces :int :write)

;the bits of +vox_mark a cell has to have, and how far from it is asked, voxels
(definput :int asks_of)
(definput :float reach_far)

;cells to each side of a piece the look out goes to, and those and its own two;
;the furthest that asks for; and what is blended is as far as this to each side
(defconst reach_cells 3 reach_span 8 reach_spare 3.0)

;the least a place in the piece can be off one of the cell so many on from the
;first of it, one way
(defun off-by :float (:int d)
	(defq cells_off (float (if (< d 0) (- d) (- d (- +vox_piece_cells 1)))))
	(max 0.0 (- (* (- cells_off 1.0) (float +vox_cell)) reach_spare)))

(defun main :void (:int i)
	(defq at (* (piece-at-index i) (float +vox_piece_cells)) cx (int (:x at)) cy (int (:y at)) cz (int (:z at)) out 0)
	(for (z 0 reach_span)
		(for (y 0 reach_span)
			(for (x 0 reach_span)
				(defq dx (- x reach_cells) dy (- y reach_cells) dz (- z reach_cells) off (vec3 (off-by dx) (off-by dy) (off-by dz)))
				(if (<= (dot off off) (* reach_far reach_far))
					(if (= (logand (elem-get seen (cell-index (logand (+ cx dx) +vox_cells_low) (logand (+ cy dy) +vox_cells_low) (logand (+ cz dz) +vox_cells_low))) asks_of) asks_of)
						(setq out 1))))))
	(elem-set pieces i out))
