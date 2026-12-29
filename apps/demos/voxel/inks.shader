;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, which of its cell's two colours each voxel is, a kernel, laid out
; as the voxels are: a bit set is ink, one clear is paper. What is of
; neither, a third in the one cell, is paper: the clash of the Spectrum.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")

(defbuffer cells :int :read)
(defbuffer lamps :int :read)
(defbuffer inks :int :write)

(definput :int scene)

(defun main :void (:int i)
	(defq u (logand i +vox_wide_low) v (>> i +vox_wide_bits) cell (elem-get cells (+ (* (>> v +vox_px_bits) +vox_cells_wide) (>> u +vox_px_bits)))
		ink (logand (>> cell +vox_ink_at) +vox_byte) at (int-at u v) lamp (elem-get lamps (lamp-index at)) out 0)
	(if (/= ink (logand cell +vox_byte))
		(for (b 0 +vox_int_bits)
			(if (= (stuff-at (+ at (bit-in b)) scene lamp (logand (>> cell +vox_is_at) +vox_byte) 1.0) ink) (setq out (logior out (<< 1 b))))))
	(elem-set inks i out))
