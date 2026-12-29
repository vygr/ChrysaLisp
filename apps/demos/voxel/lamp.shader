;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a lamp, an int to each room of the cube, +vox_lamp_room voxels each
; way: where in its room it hangs, a byte for each of x y z, and what it is
; of in the highest, 0 for a room that has none. It is a ball, carved with
; the rest of the world.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./field.shader")
(import "./layout.shader")

;which lamp a place is in the room of
(defun lamp-index :int (:vec3 at)
	(defq x (>> (int (:x at)) +vox_lamp_bits) y (>> (int (:y at)) +vox_lamp_bits) z (>> (int (:z at)) +vox_lamp_bits))
	(logior x (<< z +vox_lamps_bits) (<< y (+ +vox_lamps_bits +vox_lamps_bits))))

;where in its room one hangs, and what it is of
(defun lamp-hung :vec3 (:int lamp)
	(vec3 (float (logand lamp +vox_lamp_place)) (float (logand (>> lamp +vox_lamp_y_at) +vox_lamp_place)) (float (logand (>> lamp +vox_lamp_z_at) +vox_lamp_place))))

(defun lamp-stuff :int (:int lamp)
	(logand (>> lamp +vox_lamp_of_at) +vox_lamp_byte))

;how far a place in its room is out of a lamp, below 0 in it
(defun lamp-off :float (:vec3 at :int lamp)
	(if (= lamp 0) (return 1000.0))
	(- (length (- (mod at (float +vox_lamp_room)) (lamp-hung lamp))) (lamp-size lamp)))

;the world with its lamps: how far off what is solid a place is, and what it
;is of there, the world's own where a lamp is set in it
(defun world-off :float (:vec3 at :int scene lamp)
	(min (field at scene) (lamp-off at lamp)))

(defun world-of :int (:vec3 at :int scene lamp)
	(if (and (< (lamp-off at lamp) 1.0) (>= (field at scene) 0.0)) (lamp-stuff lamp) (matter at scene)))
