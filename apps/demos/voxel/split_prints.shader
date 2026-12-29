;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what tells a cell that is split from another, a kernel run for each:
; two ints of all that the field, ./field.shader, says at each of its voxels.
; Those that have the same are the same, and the one is made for all of them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")

(defbuffer splits :int :read)
(defbuffer lamps :int :read)
(defbuffer cells :int :read)
(defbuffer prints :int :write)

(definput :int scene)

;how far off a surface is as far as it is kept, and how near to one what it is of is asked
(defconst side 9 told_most (float +vox_off_most) of_near 2.0)

(defun main :void (:int i)
	(defq low (* (cell-at-index (elem-get splits i)) (float +vox_cell)) lamp (elem-get lamps (lamp-index low))
		;its own two colours, and how it is, before all the rest
		one (elem-get cells (elem-get splits i)) two (logxor one 1234567))
	;from its corner to that across it. How far off the surface is is kept from a
	;voxel out of that on, and that is not asked: the most of the kinds would be
	;for it, and all it tells is a little of the way out at a wall of the cell
	(for (z 0 side)
		(for (y 0 side)
			(for (x 0 side)
				(defq at (+ low (vec3 (float x) (float y) (float z))) off (clamp (world-off at scene lamp) (- 0.0 told_most) told_most)
					says (+ (* (int (floor (+ (* off 1024.0) 0.5))) 128) (if (< (abs off) of_near) (world-of at scene lamp) 0)))
				(setq one (+ (* one 31) says) two (logxor (* two 1000003) (+ says (>> two 7)))))))
	(elem-set prints (* i 2) one)
	(elem-set prints (+ (* i 2) 1) two))
