;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how far off its surface the places of a cell that is split are, a
; byte a voxel each way, a kernel run for each row of them, ./names.inc.
; From one voxel before the cell to one past it, so what is blended there asks
; no other.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")
(import "./dist.shader")

(defbuffer splits :int :read)
(defbuffer lamps :int :read)
(defbuffer pool :int :write)

;where in the pool the first of them goes
(definput :int scene begin)

(defun main :void (:int i)
	(defq cell (elem-get splits (/ i +vox_split_rows)) row (- i (* (/ i +vox_split_rows) +vox_split_rows)) low (* (cell-at-index cell) (float +vox_cell))
		lamp (elem-get lamps (lamp-index low)) at (+ low (vec3 -1.0 (float (- (- row (* (/ row +vox_split_dists) +vox_split_dists)) 1)) (float (- (/ row +vox_split_dists) 1))))
		to (+ (* (+ begin (* (/ i +vox_split_rows) +vox_split_units) +vox_split_dists_at) +vox_ints) (* row +vox_split_row)))
	(for (n 0 +vox_split_row)
		(defq packed 0)
		(for (b 0 4)
			(setq packed (logior packed (<< (dist-pack (far-off (+ at (vec3 (float (+ (* n 4) b)) 0.0 0.0)) scene lamp 0.5 (- 0.0 any_far) any_far)) (* b 8)))))
		(elem-set pool (+ to n) packed)))
