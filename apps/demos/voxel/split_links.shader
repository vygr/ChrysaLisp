;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, where what each cell that is split keeps is, put in the tree, a kernel
; run for each: many of them may have the one place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

(defbuffer splits :int :read)
(defbuffer places :int :read)
(defbuffer tree :int :write)

(defun main :void (:int i)
	(elem-set tree (+ (* (elem-get splits i) 2) 1) (logior (elem-get places i) +vox_has_voxels +vox_has_inks +vox_has_split)))
