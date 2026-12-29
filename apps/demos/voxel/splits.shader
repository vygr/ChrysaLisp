;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the cells of a world that are split, one after another, a kernel run
; for each cell, by how many are in the runs of +vox_group before its own.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer marks :int :read)
(defbuffer starts :int :read)
(defbuffer splits :int :write)

(defun main :void (:int i)
	(when (/= (logand (elem-get marks i) +vox_mark_split) 0)
		(defq from (* (/ i +vox_group) +vox_group) place (elem-get starts (/ i +vox_group)))
		(for (n 0 +vox_group)
			(if (>= (+ from n) i) (break))
			(setq place (+ place (logand (>> (elem-get marks (+ from n)) +vox_mark_split_at) 1))))
		(elem-set splits place i)))
