;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a world carved, a kernel: an int of voxels to an index, which is
; the pixel of the picture of them it is, ./names.inc
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")

(defbuffer lamps :int :read)
(defbuffer voxels :int :write)

(definput :int scene)

(defun main :void (:int i)
	(defq at (int-at (logand i +vox_wide_low) (>> i +vox_wide_bits)) lamp (elem-get lamps (lamp-index at)) out 0)
	(for (b 0 +vox_int_bits)
		(if (< (world-off (+ at (bit-in b)) scene lamp) 0.0) (setq out (logior out (<< 1 b)))))
	(elem-set voxels i out))
