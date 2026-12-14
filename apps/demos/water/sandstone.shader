;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a field, lib/mesh/field.inc: sandstone of its numbers, which
; stones.inc makes of a stone's picks. A slab of a whole bed, wide and
; flat, of many thin beds, only its edges broken; or a piece broken off
; one, blockier, of fewer beds, cut more.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how far each bed is set in or out of the stone, from the bottom; and the
;planes it is broken off by, near upright, the way out of each and how
;far out it is, four numbers, six of them
(defbuffer insets :float :read)
(defbuffer cuts :float :read)

;how wide, how deep and how high it is, how square across, how many beds,
;and where in the noise it is
(definput :float wide 0.85)
(definput :float deep 0.6)
(definput :float high 0.25)
(definput :float square 2.8)
(definput :int beds 8)
(definput :vec3 seed)

;how much its outline wavers and how fine; its top eaten down in patches,
;how fine, from how much of the noise, in how many steps of how much; how
;worn it is and how rough, each how much and how fine
(defconst outline_waver 0.35 waver_scale 1.8
	eaten_scale 2.3 eaten_from 0.42 eaten_steps 9.0 eaten_step 0.1
	slab_wear 0.05 wear_scale 4.0 slab_grit 0.025 grit_scale 9.0)

(defun field :float (:vec3 p)
	;which bed, from the bottom, and how far it is set in
	(defq px (:x p) py (:y p) pz (:z p)
		bed (int (* (/ (+ py high) (* 2.0 high)) (float beds))))
	(if (< bed 0) (setq bed 0))
	(if (> bed (- beds 1)) (setq bed (- beds 1)))
	(defq inset (elem-get insets bed)
		qx (/ px (+ wide inset)) qz (/ pz (+ deep inset)) qy (/ py high)
		;a rounded box, squarer across than up, its outline wavering
		across (* (pow (+ (pow (abs qx) square) (pow (abs qz) square)) (/ 1.0 square))
			(+ 1.0 (* outline_waver (- (noise3 (+ (vec3 (* px waver_scale) 0.0 (* pz waver_scale)) seed)) 0.5))))
		d (- (max across (abs qy)) 1.0))
	;broken off by planes, so it breaks along its beds and keeps a flat top
	;and bottom
	(for (i 0 6)
		(setq d (max d (- (dot p (vec3 (elem-get cuts (* i 4)) (elem-get cuts (+ (* i 4) 1)) (elem-get cuts (+ (* i 4) 2))))
			(elem-get cuts (+ (* i 4) 3))))))
	;its top eaten down in patches, a step at a time, so the beds under
	;show through it, ledges round each
	(defq eaten (int (* (max 0.0 (- (noise3 (+ (vec3 (* px eaten_scale) 0.0 (* pz eaten_scale)) seed)) eaten_from)) eaten_steps)))
	(setq d (max d (- py (- high (* (float eaten) eaten_step)))))
	;worn, and rough at two scales, so it is ragged even far off
	(+ d (* slab_wear (noise3 (+ (* p wear_scale) seed))) (* slab_grit (noise3 (+ (* p grit_scale) seed)))))
