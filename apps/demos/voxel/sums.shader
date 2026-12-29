;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how much of a pool each run of +vox_group cells keeps, or pieces, a
; kernel: one after another they say where each run begins, ./grid.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./layout.shader")

(defbuffer marks :int :read)
(defbuffer sums :int :write)

;is it only how many are split that is asked
(definput :int splits)

(defun main :void (:int i)
	(defq all 0)
	(for (n 0 +vox_group)
		(defq mark (elem-get marks (+ (* i +vox_group) n)))
		(setq all (+ all (if (= splits 0) (units-of mark) (logand (>> mark +vox_mark_split_at) 1)))))
	(elem-set sums i all))
