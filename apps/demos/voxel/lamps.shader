;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the lamps of a world, a kernel, ./lamp.shader: some rooms of the
; cube have one, hung in the open a little way off what there is there, so
; there is something for it to light.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./lamp.shader")

(defbuffer lamps :int :write)

(definput :int scene)

;how many places in a room are tried, how much of the rooms may have one, and
;the least and most voxels off what is there
(defconst tries 8 share 0.45 near_least 14.0 near_most 44.0)


;a lamp's int, where in its room and what it is of
(defun lamp-int :int (:vec3 in :int stuff)
	(logior (int (:x in)) (<< (int (:y in)) +vox_lamp_y_at) (<< (int (:z in)) +vox_lamp_z_at) (<< stuff +vox_lamp_of_at)))

;the halls' own: in the middle of some of the whole bays, dim, and most by
;candle, and dark between them
(defconst hall_share 0.36 hall_high 80.0)

(defun hall-lamp :int (:vec3 room)
	(if (or (> (:y room) 4.5) (> (mod (:y room) 2.0) 0.5) (not (whole-bay (* (+ (:xz room) 0.5) bay))) (> (lattice3 (+ room 31.0)) hall_share))
		(return 0))
	(lamp-int (vec3 64.0 (+ hall_high (floor (* 16.0 (lattice3 (+ room 3.0))))) 64.0)
		(if (< (lattice3 (+ room 17.0)) 0.8) +vox_mat_candle +vox_mat_moonlit)))

;the station's, small ones: half in each arch of its ring from under it, and
;in its ceiling at each corner, and one over each corner of the garden's pool. The rooms that are out by its walls are where the ring is
(defun station-lamp :int (:vec3 room)
	(defq from (- (* (+ room 0.5) bay) hub) side (vec2 (if (< (:x from) 0.0) -1.0 1.0) (if (< (:z from) 0.0) -1.0 1.0)) out (abs (:xz from))
		far_out (- ring_out (* 3.5 bay)))
	(if (/= (:y room) 4.0) (return 0))
	(if (< (max (:x out) (:y out)) bay)
		(return (logior +vox_lamp_small (lamp-int (+ 64.0 (vec3 (* -28.0 (:x side)) -12.0 (* -28.0 (:y side)))) +vox_mat_lamp_plain))))
	(if (< (max (:x out) (:y out)) (* 3.0 bay)) (return 0))
	(defq at (* side (float +vox_fine) (vec2 (if (> (:x out) (* 3.0 bay)) far_out 0.0) (if (> (:y out) (* 3.0 bay)) far_out 0.0))))
	(logior +vox_lamp_small (lamp-int (+ 64.0 (vec3 (:x at) (if (> (min (:x out) (:y out)) (* 3.0 bay)) 30.0 22.0) (:y at))) +vox_mat_lamp_plain)))

(defun main :void (:int i)
	(defq room (vec3 (float (logand i +vox_lamps_low)) (float (>> i (+ +vox_lamps_bits +vox_lamps_bits))) (float (logand (>> i +vox_lamps_bits) +vox_lamps_low)))
		seed (+ room (* 23.0 (float (+ scene 1)))) lamp 0)
	(cond
		((= scene +vox_scene_halls) (setq lamp (hall-lamp room)))
		((= scene +vox_scene_station) (setq lamp (station-lamp room)))
		((< (lattice3 (+ seed 5.0)) share)
			(for (n 0 tries)
				(when (= lamp 0)
					(defq k (* 11.0 (float n))
						in (floor (+ (float +vox_lamp_halo) (* (float (- +vox_lamp_room (* 2 +vox_lamp_halo))) (vec3 (lattice3 (+ seed k)) (lattice3 (+ seed k 3.0)) (lattice3 (+ seed k 7.0))))))
						off (:w (way-off (+ in (* room (float +vox_lamp_room))) scene)))
					(if (and (> off near_least) (< off near_most))
						(setq lamp (lamp-int in (+ +vox_mat_lamp_warm (int (* 3.99 (lattice3 (+ seed 9.0))))))))))))
	(elem-set lamps i lamp))
