;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, how what was carved truly lies, a kernel, an int to each block of 4
; voxels each way: the way out of it at the block's middle, 24 bits, and how
; far off its surface that is, 8 bits. A bit a voxel can not say how a
; curve leans, the field it was carved from does, ./field.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")
(import "./lean.shader")

(defbuffer lamps :int :read)
(defbuffer leans :int :write)

(definput :int scene)

(defun main :void (:int i)
	(defq u (logand i +vox_leans_wide_low) v (>> i +vox_leans_wide_bits)
		bz (logior (/ u +vox_blocks) (<< (/ v +vox_blocks) +vox_leans_slices_bits))
		at (* (+ (vec3 (float (logand u +vox_blocks_low)) (float (logand v +vox_blocks_low)) (float bz)) 0.5) (float +vox_block))
		;of the middle of its cell's first voxel, as cells.shader asks it
		how (manner (+ (* (floor (/ at (float +vox_cell))) (float +vox_cell)) 0.5) scene)
		lean (if (= (logand how +vox_is_faceted) 0) (way-off at scene) (way-faced at scene)) lamp (elem-get lamps (lamp-index at)) off (lamp-off at lamp))
	;a lamp nearer than the rest of the world
	(when (< off (:w lean))
		(defq up (vec3 0.0 0.02 0.0) from (- (mod at (float +vox_lamp_room)) (lamp-hung lamp)))
		(setq lean (vec4 (normalize (+ from up)) off)))
	(elem-set leans i (lean-pack (:xyz lean) (:w lean))))
