;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what tells a cell that is split from another, a kernel run for each:
; two ints of all that the field, ./field.shader, says at each of its voxels.
; Those that have the same are the same, and the one is made for all of them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./layout.shader")

(defbuffer splits :int :read)
(defbuffer lamps :int :read)
(defbuffer prints :int :write)

(definput :int scene)

(defconst side 9)

(defun main :void (:int i)
	(defq low (* (cell-at-index (elem-get splits i)) (float +vox_cell)) lamp (elem-get lamps (lamp-index low)) one 77 two 1234567)
	;from its corner to that across it
	(for (z 0 side)
		(for (y 0 side)
			(for (x 0 side)
				(defq at (+ low (vec3 (float x) (float y) (float z))) off (world-off at scene lamp)
					says (+ (* (int (floor (+ (* (clamp off -32.0 32.0) 1024.0) 0.5))) 128) (world-of at scene lamp)))
				(setq one (+ (* one 31) says) two (logxor (* two 1000003) (+ says (>> two 7)))))))
	(elem-set prints (* i 2) one)
	(elem-set prints (+ (* i 2) 1) two))
