;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the leans of a world, ./tree.shader, a kernel run for each piece of
; them: where it is, 0 the first for one not kept, and if it is its leans.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./place.shader")

(defbuffer leans :int :read)
(defbuffer lean_table :int :write)
(defbuffer lean_pool :int :write)

(defun main :void (:int i)
	(defq at (* (piece-at-index i) (float +vox_piece)) bx (int (:x at)) by (int (:y at)) bz (int (:z at)) place 0)
	(when (/= (elem-get marks i) 0)
		(setq place (place-of i))
		(for (n 0 +vox_piece_ints)
			(defq x (logand n +vox_piece_low) y (logand (>> n +vox_piece_bits) +vox_piece_low) z (>> n (* 2 +vox_piece_bits)))
			(elem-set lean_pool (+ (* place +vox_piece_ints) n) (elem-get leans (block-index (+ bx x) (+ by y) (+ bz z))))))
	(elem-set lean_table i place))
