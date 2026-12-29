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

;how far off a surface is, by the field and how steep that is, on the side of
;the place, each way, it goes up or down the slower on: where it jumps the
;other has the jump in it. But at an edge, or in the middle of what is thin,
;that may be next to none, so it is no less than the faster is, if that is
;less than 1, or than 1
(defun far-off :float (:vec3 at)
	(defq mid (field at scene)
		low (abs (- (vec3 (field (- at (vec3 1.0 0.0 0.0)) scene) (field (- at (vec3 0.0 1.0 0.0)) scene) (field (- at (vec3 0.0 0.0 1.0)) scene)) mid))
		high (abs (- (vec3 (field (+ at (vec3 1.0 0.0 0.0)) scene) (field (+ at (vec3 0.0 1.0 0.0)) scene) (field (+ at (vec3 0.0 0.0 1.0)) scene)) mid))
		steep (max (length (min low high)) (min 1.0 (length (max low high)))))
	(min (/ mid (max steep 0.0001)) (lamp-off at (elem-get lamps (lamp-index at)))))

(defun main :void (:int i)
	(defq at (* (piece-at-index i) (float (* +vox_piece +vox_block))) place 0)
	(when (/= (elem-get marks i) 0)
		(setq place (place-of i))
		(for (n 0 +vox_dist_ints)
			(defq from (vec3 0.0 (float (logand (>> n 1) +vox_dist_piece_low)) (float (>> n 4))) packed 0)
			(for (b 0 4)
				(defq on (+ from (vec3 (float (+ (* (logand n 1) 4) b)) 0.0 0.0)))
				(setq packed (logior packed (<< (dist-pack (far-off (+ at (* on (float +vox_dist))))) (* b 8)))))
			(elem-set dist_pool (+ (* place +vox_dist_ints) n) packed)))
	(elem-set dist_table i place))
