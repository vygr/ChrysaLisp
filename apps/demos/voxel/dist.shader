;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how far off a surface is as a byte, 0 deep in and 254 far out,
; +vox_off_most voxels each way: finer the nearer it is, by the square, as
; what is met and how it leans are both told by the bytes next to it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

(defconst dist_none 127.0)

(defun dist-pack :int (:float off)
	(defq much (sqrt (min 1.0 (/ (abs off) (float +vox_off_most)))))
	(int (+ (floor (+ (* (if (< off 0.0) (- much) much) dist_none) 0.5)) dist_none)))

(defun dist-unpack :float (:int packed)
	(defq much (- (/ (float packed) dist_none) 1.0))
	(* much (abs much) (float +vox_off_most)))
