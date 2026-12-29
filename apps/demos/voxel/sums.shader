;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how much of a pool each run of +vox_group cells keeps, or pieces, a
; kernel: one after another they say where each run begins, ./grid.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer marks :int :read)
(defbuffer sums :int :write)

(defun main :void (:int i)
	(defq all 0)
	(for (n 0 +vox_group)
		(setq all (+ all (units-of (elem-get marks (+ (* i +vox_group) n))))))
	(elem-set sums i all))
