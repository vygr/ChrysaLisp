;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a lamp, an int to each room of the cube, +vox_lamp_room voxels each
; way: where in its room it hangs, a byte for each of x y z, and what it is
; of in the highest, 0 for a room that has none. It is a ball, or a
; lantern, carved with the rest of the world.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./field.shader")
(import "./layout.shader")

;which lamp a place is in the room of
(defun lamp-index :int (:vec3 at)
	(defq x (>> (int (:x at)) +vox_lamp_bits) y (>> (int (:y at)) +vox_lamp_bits) z (>> (int (:z at)) +vox_lamp_bits))
	(logior x (<< z +vox_lamps_bits) (<< y (+ +vox_lamps_bits +vox_lamps_bits))))

;what one is of
(defun lamp-stuff :int (:int lamp)
	(logand (>> lamp +vox_lamp_of_at) +vox_byte))

;how far a place in its room is out of a lamp, below 0 in it
(defun lamp-off :float (:vec3 at :int lamp)
	(if (= lamp 0) (return nowhere))
	(lamp-from (- (mod at (float +vox_lamp_room)) (lamp-hung lamp)) lamp))

;the world with its lamps: how far off what is solid a place is, and what it
;is of there, the world's own where a lamp is set in it
(defun world-off :float (:vec3 at :int scene lamp)
	(min (field at scene) (lamp-off at lamp)))

(defun world-of :int (:vec3 at :int scene lamp)
	(if (and (< (lamp-off at lamp) 1.0) (>= (field at scene) 0.0)) (lamp-stuff lamp) (matter at scene)))

;one of the three ways, and one of the six sides, that many out: what is asked
;of the field at each is asked in a loop, as a GPU's compiler puts all the
;field in at every place it is called from, and takes a second over each
(defun along :vec3 (:int n)
	(vec3 (if (= n 0) 1.0 0.0) (if (= n 1) 1.0 0.0) (if (= n 2) 1.0 0.0)))

(defun beside :vec3 (:int n :float out)
	(* (along (>> n 1)) (if (= (logand n 1) 0) (- 0.0 out) out)))

;how far off a surface is, by the field and how steep that is, on the side of
;the place, each way, it goes up or down the slower on: where it jumps the
;other has the jump in it. But at an edge, or in the middle of what is thin,
;that may be next to none, so it is no less than the faster is, if that is
;less than 1, or than 1. Only from least to most by the field, past those it is
;as the field has it, with nothing more asked: from -any_far to any_far is
;all there is
(defconst any_far 1000000.0)

(defun far-off :float (:vec3 at :int scene lamp :float big least most)
	(defq mid 0.0 low (vec3 0.0) high (vec3 0.0))
	;the place itself, then each side of it
	(for (n 0 +vox_sided)
		(defq side (- n 1) got (field (if (= n 0) at (+ at (beside side big))) scene))
		(if (= n 0)
			(progn
				(setq mid got)
				(if (or (< mid least) (>= mid most)) (return (min mid (lamp-off at lamp)))))
			(progn
				(defq goes (* (along (>> side 1)) (abs (- got mid))))
				(if (= (logand side 1) 0) (setq low (+ low goes)) (setq high (+ high goes))))))
	(defq steep (/ (max (length (min low high)) (min big (length (max low high)))) big))
	(min (/ mid (max steep 0.0001)) (lamp-off at lamp)))

;how a cell is, the bits of +vox_is, by the middle of its first voxel: as the
;world has it, or as a lamp is that it is by, and nearer than what that hangs from
(defun cell-how :int (:vec3 low :int scene lamp)
	(defq mid (+ low (* 0.5 (- (float +vox_cell) 1.0))) mid_off (field mid scene) mid_lamp (lamp-off mid lamp))
	(if (and (> mid_off 0.0) (< mid_lamp (min mid_off (float +vox_cell))))
		(if (lamp-box lamp) 0 +vox_is_smooth)
		(manner low scene)))

;how far off what is smooth its voxels go, that are there for a ray to look in
;for the surface that goes through them: a little more than a voxel's middle is
;from its corner, so all of it is in some; and past what the field says there
;it is none of them, however steep that is
(defconst fat 0.9 fat_most 3.0)

(defun rounded :bool (:int how)
	(= (logand how +vox_is_cut) +vox_is_smooth))

;is there a voxel at a place, by how its cell is and how big the voxel is
(defun there-at :bool (:vec3 at :int scene lamp how :float big)
	(defq round_too (rounded how))
	(< (far-off at scene lamp big 0.0 (if round_too (* big fat_most) 0.0)) (if round_too (* big fat) 0.0)))

;what one is of: in a world that says it by place, what its own is. In the rest,
;by the surface of what is smooth, in it or out, what the place on that nearest
;to it is, a little in, so all those round a place there say the one of it. How far
;in, how near is by it, both voxels, and how steep the least the field is that
;leads to it
(defconst under 0.3 by_surface 2.0 least_steep 0.3)

(defun stuff-at :int (:vec3 at :int scene lamp how :float big)
	(defq off 0.0 in at up (vec3 0.0) got 0.0)
	;the place itself, each side of it, and then where it goes by those
	(for (n 0 +vox_sided_on)
		(defq side (- n 1) by (cond ((= n 0) at) ((> n +vox_sides) in) (:t (+ at (beside side (* 0.5 big))))))
		(setq got (field by scene))
		(defq there_off (min got (lamp-off by lamp)))
		(cond
			((= n 0)
				(setq off there_off)
				(if (or (by-place scene) (not (rounded how)) (<= off (* big (- 0.0 by_surface)))) (break)))
			((<= n +vox_sides)
				(setq up (+ up (* (beside side 1.0) there_off)))
				(when (= n +vox_sides)
					;how much it goes up in a voxel
					(defq steep (/ (length up) big))
					(if (> steep least_steep)
						(setq in (- at (* (/ up (length up)) (+ (clamp (/ off steep) (* big (- 0.0 by_surface)) (* big by_surface)) (* big under))))))))))
	(if (and (< (lamp-off in lamp) 1.0) (>= got 0.0)) (lamp-stuff lamp) (matter in scene)))
