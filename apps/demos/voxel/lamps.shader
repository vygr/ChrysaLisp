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
(defconst tries 8 share 0.45 near_least 14.0 near_most 44.0
	;the kinds of those, a little less so that none is one past them
	hung_kinds (* 0.9975 (float (+ 1 (- +vox_mat_hung_last +vox_mat_hung_first)))))


;how many steps a room is, and its middle, voxels
(defconst room_steps (/ (float +vox_lamp_room) fine) room_mid (* 0.5 (float +vox_lamp_room))
	;half of one in steps, how many the last is from the middle of the cube, and
	;half of a lamp that is a box: a panel up or a lantern flat, and a lantern up
	room_half (* 0.5 room_steps) room_last (- (* 0.5 (float +vox_lamps)) 1.0)
	lamp_thin (/ (* 0.5 (float +vox_cell)) fine) lamp_tall (/ (float +vox_cell) fine))

;a lamp's int, where in its room and what it is of
(defun lamp-int :int (:vec3 in :int stuff)
	(logior (int (:x in)) (<< (int (:y in)) +vox_lamp_y_at) (<< (int (:z in)) +vox_lamp_z_at) (<< stuff +vox_lamp_of_at)))

;the halls' own: in the middle of some of the whole bays, dim, and most by
;candle, and dark between them
(defconst hall_share 0.36 hall_high 80.0)

(defun hall-lamp :int (:vec3 room)
	(if (or (> (:y room) 4.5) (> (mod (:y room) 2.0) 0.5) (not (whole-bay (* (+ (:xz room) 0.5) bay))) (> (lattice3 (+ room 31.0)) hall_share))
		(return 0))
	(lamp-int (vec3 room_mid (+ hall_high (floor (* 16.0 (lattice3 (+ room 3.0))))) room_mid)
		(if (< (lattice3 (+ room 17.0)) 0.8) +vox_mat_candle +vox_mat_moonlit)))

;where the station's hang, by how high the room is, and how far each way
;from the middle, in steps: a lantern on each post by the garden's pool and
;four panels in the hall's ceiling; a panel under each arch of a ring and a
;lantern in each corner of it, out of the way of the well there; eight in the
;hangar; one in each lookout, and a red one on each mast
(defun station-lamp :int (:vec3 room)
	(defq from (- (* (+ room 0.5) room_steps) hub) side (vec3 (if (< (:x from) 0.0) -1.0 1.0) 1.0 (if (< (:z from) 0.0) -1.0 1.0)) out (abs from)
		;how many rooms from the middle, and how far from it the last are
		at_x (floor (/ (:x out) room_steps)) at_z (floor (/ (:z out) room_steps)) far_out (- ring_out (* (+ room_last 0.5) room_steps))
		upper (< (abs (:y from)) room_half) lower (< (abs (+ (:y from) decks)) room_half) corner (and (= at_x room_last) (= at_z room_last))
		at (vec3 0.0) shape (logior +vox_lamp_small +vox_lamp_box +vox_lamp_flat) of +vox_mat_lamp_plain)
	(cond
		((and upper (= (max at_x at_z) 0.0))
			(setq at (vec3 (- pool_post room_half) (+ pool_post_high lamp_tall) (- pool_post room_half)) shape (logior +vox_lamp_small +vox_lamp_box)))
		((and lower (= (max at_x at_z) 0.0)) (setq at (vec3 -12.0 (- hall_top lamp_thin) -12.0) of +vox_mat_lamp_work))
		((and (or upper lower) corner) (setq at (vec3 (- (+ far_out well_room) lamp_thin) lamp_tall (- (+ far_out well_room) lamp_thin)) shape (logior +vox_lamp_small +vox_lamp_box)))
		((and (or upper lower) (= (max at_x at_z) room_last)) (setq at (vec3 (if (= at_x room_last) far_out 0.0) (- arch_high lamp_thin) (if (= at_z room_last) far_out 0.0))))
		((and (= at_z 0.0) (< at_x 2.0) (< (abs (- (:y from) hangar_top)) room_half)) (setq at (vec3 0.0 (- hangar_top lamp_thin (:y from)) -4.0) of +vox_mat_lamp_work))
		((and corner (< (abs (- (:y from) look_top)) room_half)) (setq at (vec3 far_out (- look_top lamp_thin (:y from)) far_out)))
		((and corner (< (abs (- (:y from) mast_top)) room_half)) (setq at (vec3 far_out (- (+ mast_top lamp_thin) (:y from)) far_out) of +vox_mat_lamp_rose))
		(:t (return 0)))
	(logior shape (lamp-int (+ room_mid (* at side (float +vox_fine))) of)))

;the city's own: a lantern on the post at the corner of each plot, a room a
;plot, and the rest hung high up between the towers
(defun street-lamp :int (:vec3 room)
	(if (> (:y room) 0.5) (return 0))
	(defq out (- room_mid (* (- (* 0.5 plot) lamp_out) (float +vox_fine))))
	(logior +vox_lamp_box +vox_lamp_small (lamp-int (vec3 out (+ (* lamp_high (float +vox_fine)) (float +vox_cell)) out) +vox_mat_street_lamp)))

;the chapel's: a candle hung each side of the middle in each bay
(defun chapel-lamp :int (:vec3 room)
	(defq from (abs (- (* (+ room 0.5) room_steps) church)))
	(if (or (> (:x from) nave_wide) (> (:z from) nave_long) (/= (:y room) 1.0)) (return 0))
	(logior +vox_lamp_small (lamp-int (vec3 room_mid (float (+ +vox_lamp_halo +vox_cell)) room_mid) +vox_mat_taper)))

;the works': one on each of its posts
(defun works-lamp :int (:vec3 room)
	(defq at (- room 2.0))
	(if (or (/= (:y room) 1.0) (or (or (< (min (:x at) (:z at)) -0.5) (> (max (:x at) (:z at)) 3.5)) (not (has-lamp (:x at) (:z at))))) (return 0))
	(lamp-int (vec3 room_mid) +vox_mat_reading_lamp))

;the castle's: two lanterns that hang in its hall, and one on each tower of its gate
(defun castle-lamp :int (:vec3 room)
	(defq from (- (* (+ room 0.5) room_steps) keep) side (if (< (:x from) 0.0) -1.0 1.0))
	(cond
		((or (> (abs (:x from)) room_steps) (/= (:y room) 1.0)) 0)
		((< (abs (+ (:z from) great_back)) 1.0) (logior +vox_lamp_small (lamp-int (vec3 room_mid 40.0 room_mid) +vox_mat_lamp_warm)))
		((< (abs (- (:z from) 96.0)) 1.0) (logior +vox_lamp_small +vox_lamp_box (lamp-int (vec3 (- room_mid (* 16.0 side)) 36.0 (+ room_mid 50.0)) +vox_mat_taper)))
		(:t 0)))

;the clock's: one hung in each corner of its cabinet
(defun clock-lamp :int (:vec3 room)
	(defq from (- (* room room_steps) case_mid) in (- (vec3 (if (< (:x from) 0.0) (- 0.0 case_lamp) case_lamp) case_lamp_high (if (< (:z from) 0.0) (- 0.0 case_lamp) case_lamp)) from))
	(if (or (< (min (:x in) (min (:y in) (:z in))) 0.0) (>= (max (:x in) (max (:y in) (:z in))) room_steps)) (return 0))
	(logior +vox_lamp_small (lamp-int (* in (float +vox_fine)) +vox_mat_lamp_warm)))

(defun main :void (:int i)
	(defq room (vec3 (float (logand i +vox_lamps_low)) (float (>> i (+ +vox_lamps_bits +vox_lamps_bits))) (float (logand (>> i +vox_lamps_bits) +vox_lamps_low)))
		seed (+ room (* 23.0 (float (+ scene 1)))) lamp 0)
	(cond
		((= scene +vox_scene_halls) (setq lamp (hall-lamp room)))
		((= scene +vox_scene_station) (setq lamp (station-lamp room)))
		((= scene +vox_scene_chapel) (setq lamp (chapel-lamp room)))
		((= scene +vox_scene_works) (setq lamp (works-lamp room)))
		((= scene +vox_scene_clock) (setq lamp (clock-lamp room)))
		((= scene +vox_scene_castle) (setq lamp (castle-lamp room)))
		((and (= scene +vox_scene_towers) (< (:y room) 1.5)) (setq lamp (street-lamp room)))
		((< (lattice3 (+ seed 5.0)) share)
			(for (n 0 tries)
				(when (= lamp 0)
					(defq k (* 11.0 (float n))
						in (floor (+ (float +vox_lamp_halo) (* (float (- +vox_lamp_room (* 2 +vox_lamp_halo))) (vec3 (lattice3 (+ seed k)) (lattice3 (+ seed k 3.0)) (lattice3 (+ seed k 7.0))))))
						off (:w (way-off (+ in (* room (float +vox_lamp_room))) scene)))
					(if (and (> off near_least) (< off near_most))
						(setq lamp (lamp-int in (+ +vox_mat_hung_first (int (* hung_kinds (lattice3 (+ seed 9.0))))))))))))
	(elem-set lamps i lamp))
