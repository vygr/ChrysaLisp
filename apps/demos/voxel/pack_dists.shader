;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how far off its surface the places of a world are, ./tree.shader, a
; kernel run for each piece: where it is, 0 the first for one not kept, and
; if it is, a byte to each +vox_dist voxels each way, by the field it was
; carved from, ./field.shader, four to an int along x.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./dist.shader")
(import "./place.shader")

(defbuffer lamps :int :read)
(defbuffer dist_table :int :write)
(defbuffer dist_pool :int :write)

(definput :int scene)

(defun main :void (:int i)
	;each a corner of voxels, the lamp that of the room of all the piece
	(defq at (* (piece-at-index i) (float (* +vox_piece +vox_block))) place 0 lamp (elem-get lamps (lamp-index at)))
	(when (/= (elem-get marks i) 0)
		(setq place (place-of i))
		(for (n 0 +vox_dist_ints)
			(defq from (vec3 0.0 (float (logand (>> n 1) +vox_dist_piece_low)) (float (>> n 4))) packed 0)
			(for (b 0 4)
				(defq on (+ from (vec3 (float (+ (* (logand n 1) 4) b)) 0.0 0.0)))
				(setq packed (logior packed (<< (dist-pack (far-off (+ at (* on (float +vox_dist))) scene lamp 1.0 (- 0.0 any_far) any_far)) (* b 8)))))
			(elem-set dist_pool (+ (* place +vox_dist_ints) n) packed)))
	(elem-set dist_table i place))
