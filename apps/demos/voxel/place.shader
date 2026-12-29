;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, where in a pool what a cell keeps goes, or a piece, by where its run
; of +vox_group begins and what those of the run before it keep.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer marks :int :read)
(defbuffer starts :int :read)

(defun place-of :int (:int i)
	(defq from (* (/ i +vox_group) +vox_group) place (elem-get starts (/ i +vox_group)))
	(for (n 0 +vox_group)
		(if (>= (+ from n) i) (break))
		(setq place (+ place (units-of (elem-get marks (+ from n))))))
	place)
