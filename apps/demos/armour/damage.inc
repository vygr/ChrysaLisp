;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the battle's marks on the ground: a picture of all the city, a
; texel of it so many metres, ground_lit.shader's damage_map, its red how
; burnt, its green how much grit lies there, its blue how deep a crater,
; each of 255. A blast near the ground burns it, throws grit and digs a
; crater, the nearer the more; a piece of rubble let go of leaves its grit
; where it lay. Drawn into the once, kept for good, never a body of the
; world nor a draw of its own: the evidence of the battle that stays.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/canvas/lisp.inc")
(import "lib/gpu/tris.inc")
(import "./city.inc")

;the texels across; how many a metre; how often at most the GPU is given
;the picture again as it is marked, in seconds; a blast's burn, how far
;out, its crater, its share of that, and its grit; a piece's grit, how far
;out at least, a share of its size, and how much
(defq +damage_side 1024 +damage_per (/ (n2d 1024) (* +city_half +double_2)) +damage_every +double_1/4
	+burn_reach (n2d 6) +burn_most (n2d 200) +dent_share (n2d 0.4) +dent_most (n2d 255) +blast_grit (n2d 70)
	+grit_least (n2d 1.25) +grit_share (n2d 0.6) +grit_most (n2d 90))

(defun damage-add (old shift v)
	; (damage-add old shift v) -> num
	;a texel with v more of its channel at shift, no more than 255
	(defq c (logand (>> old shift) 0xff))
	(+ old (<< (- (min 255 (+ c v)) c) shift)))

(defun damage-deeper (old v)
	; (damage-deeper old v) -> num
	;a texel's crater as deep as v, if that is deeper
	(+ (logand old 0xffff00) (max (logand old 0xff) v)))

(defun damage-stamp (this x z r f)
	; (damage-stamp this x z r f)
	;each texel within r metres of x z made (f d old), d how far it is of
	;r, old what it was
	(defq n +damage_side marks (get :marks this) c (get :canvas this)
		x (+ x +city_half) z (+ z +city_half)
		i0 (max 0 (n2i (floor (* (- x r) +damage_per)))) i1 (min (dec n) (n2i (floor (* (+ x r) +damage_per))))
		j (max 0 (n2i (floor (* (- z r) +damage_per)))) j1 (min (dec n) (n2i (floor (* (+ z r) +damage_per)))))
	(while (<= j j1)
		(defq i i0 dz (- (/ (+ (n2d j) +double_1/2) +damage_per) z))
		(while (<= i i1)
			(defq dx (- (/ (+ (n2d i) +double_1/2) +damage_per) x) d (sqrt (+ (* dx dx) (* dz dz))))
			(when (< d r)
				(defq k (+ i (* j n)) old (elem-get marks k) new (f (/ d r) old))
				(when (/= new old)
					(elem-set marks k new)
					(.-> c (:set_color (+ 0xff000000 new)) (:plot i j))
					(def this :dirty :t)))
			(++ i))
		(++ j)))

(defclass Damage () :nil
	; (Damage) -> damage
	;the city's ground unmarked
	(defq c (Canvas +damage_side +damage_side 1))
	(.-> c (:set_color 0xff000000) (:fbox 0 0 +damage_side +damage_side))
	(def this :canvas (shader-strip-picture c) :marks (fill (nums) (* +damage_side +damage_side) 0)
		:dirty :nil :gen 0 :sent +double_0)

	(defmethod :blast (x z strength &optional far)
		; (. damage :blast x z strength [far]) -> damage
		;a blast near the ground at x z, strength 1 on it to 0 as far above
		;it as it reaches: the ground burnt, grit thrown, a crater dug; half
		;as far round as far, a missile's reach, if given
		(defq r (* (if far (* far +double_1/2) +burn_reach) (+ +double_1/2 (* +double_1/2 strength))))
		(damage-stamp this x z r (lambda (d old)
			(defq out (- +double_1 d) dd (/ d +dent_share))
			(setq old (damage-add (damage-add old 16 (n2i (* strength out +burn_most))) 8 (n2i (* out +blast_grit))))
			(if (< dd +double_1) (damage-deeper old (n2i (* strength (- +double_1 (* dd dd)) +dent_most))) old)))
		this)

	(defmethod :grit (x z size)
		; (. damage :grit x z size) -> damage
		;a piece of rubble's grit where it lay, so big
		(damage-stamp this x z (max +grit_least (* size +grit_share))
			(lambda (d old) (damage-add old 8 (n2i (* (- +double_1 d) +grit_most)))))
		this)

	(defmethod :picture (seconds)
		; (. damage :picture seconds) -> canvas
		;the picture for the ground, given the GPU again, a generation on,
		;(shader-strip-texture), if it was marked, no more often than so
		(when (and (get :dirty this) (> (- seconds (get :sent this)) +damage_every))
			(defq gen (inc (get :gen this)))
			(def (get :canvas this) :picture_gen gen)
			(def this :gen gen :sent seconds :dirty :nil))
		(get :canvas this))
	)
