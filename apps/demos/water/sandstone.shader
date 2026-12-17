;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a field, lib/mesh/field.inc: sandstone of its numbers, which
; stones.inc makes of a stone's picks. A slab of a whole bed, wide and
; flat, of many thin beds, only its edges broken; or a piece broken off
; one, blockier, of fewer beds, cut more.
;
; All of it is how far the stone goes along each way out from its
; middle: bed by bed, as far as the way leaves the outline of the bed it
; is in, its top eaten down in steps only toward its edge, broken off by
; its planes, and worn and rough at its face. So every way out leaves the
; stone the once, and its surface is always the one closed piece, of any
; numbers: no ledge left on nothing, no flake of its top or its wear
; apart from it, as lib/mesh/rock.shader's rocks.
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

;how much its outline wavers and how fine; its top eaten down in steps
;toward its edge, how fine the noise of where and how much, from how
;much of that noise, in how many steps of how much at most, from how far
;in at least and how much more; how worn it is and how rough, each how
;much and how fine
(defconst outline_waver 0.35 waver_scale 1.8
	eaten_scale 2.3 eaten_from 0.42 eaten_steps 9.0 eaten_step 0.1 eaten_in 0.35 eaten_in_spread 0.5
	slab_wear 0.05 wear_scale 4.0 slab_grit 0.025 grit_scale 9.0 slab_tiny "0.000001" slab_far 1000.0 slab_inside 0.9)

(defun slab_across :float (:float x z)
	;how far across a rounded box a place level with its middle is, 1 at
	;its outline, squarer across than up: as far again a place as far again
	(pow (+ (pow (abs x) square) (pow (abs z) square)) (/ 1.0 square)))

(defun field :float (:vec3 p)
	;the way out from the middle, and how far along it p is; the way
	;across, level, and where on the outline it is, of its wide and deep
	(defq s (sqrt (+ (dot p p) slab_tiny)) u (/ p s) ux (:x u) uy (:y u) uz (:z u)
		lx (/ ux (sqrt (+ (* ux ux) (* uz uz) slab_tiny))) lz (/ uz (sqrt (+ (* ux ux) (* uz uz) slab_tiny)))
		edge (/ 1.0 (max (slab_across (/ lx wide) (/ lz deep)) slab_tiny))
		ex (* lx edge) ez (* lz edge)
		;its outline wavering, the noise at the outline that way
		w (/ 1.0 (+ 1.0 (* outline_waver (- (noise3 (+ (vec3 (* ex waver_scale) 0.0 (* ez waver_scale)) seed)) 0.5))))
		;the beds, how thick, and which the way starts in, up or down from
		;the middle, and where it leaves it
		thick (/ (* 2.0 high) (float beds)) up (>= uy 0.0) bed (int (/ high thick)) step 1 far slab_far t_in 0.0)
	(when (not up) (setq bed (- bed 1) step -1))
	(if (> bed (- beds 1)) (setq bed (- beds 1)))
	(if (< bed 0) (setq bed 0))
	;bed by bed along the way: as far as it leaves the outline of the bed
	;it is in, or as far as it comes to a bed set in from that, or the top
	;or bottom of it all
	(for (i 0 32)
		(if (< i beds)
			(progn
				(defq inset (elem-get insets bed)
					t_side (/ w (max (slab_across (/ ux (+ wide inset)) (/ uz (+ deep inset))) slab_tiny))
					t_out slab_far)
				(if up
					(if (> uy slab_tiny) (setq t_out (/ (+ (- high) (* (float (+ bed 1)) thick)) uy)))
					(if (< uy (- slab_tiny)) (setq t_out (/ (+ (- high) (* (float bed) thick)) uy))))
				(cond
					((<= t_side t_in) (setq far t_in) (break))
					((< t_side t_out) (setq far t_side) (break)))
				(setq t_in t_out bed (+ bed step))
				(when (or (< bed 0) (> bed (- beds 1)))
					(setq far t_out)
					(break)))))
	;its top eaten down in steps toward its edge, so the beds under show
	;through it, ledges round each: from how far in, the noise at the
	;outline that way, in so many steps, each further out, and as far as
	;the way comes to the top of the step it is over
	(when (> uy slab_tiny)
		(defq n (int (* (max 0.0 (- (noise3 (+ (vec3 (* ex eaten_scale) 0.0 (* ez eaten_scale)) seed)) eaten_from)) eaten_steps))
			from (+ eaten_in (* eaten_in_spread (noise3 (+ (vec3 (* ez eaten_scale) 7.0 (* ex eaten_scale)) seed))))
			reach (/ w (max (slab_across (/ ux wide) (/ uz deep)) slab_tiny)) t_at 0.0)
		(if (> n (int (/ high eaten_step))) (setq n (int (/ high eaten_step))))
		(for (j 0 10)
			(if (<= j n)
				(progn
					(defq t_next slab_far t_top (/ (- high (* (float j) eaten_step)) uy))
					(if (< j n) (setq t_next (* reach (+ from (* (- 1.0 from) (/ (float j) (float n)))))))
					(when (< t_top t_next)
						(setq far (min far (max t_top t_at)))
						(break))
					(setq t_at t_next)))))
	;broken off by planes, so it breaks along its beds and keeps a flat top
	;and bottom: as far as the way crosses each
	(for (i 0 6)
		(defq nu (dot u (vec3 (elem-get cuts (* i 4)) (elem-get cuts (+ (* i 4) 1)) (elem-get cuts (+ (* i 4) 2)))))
		(if (> nu 0.0) (setq far (min far (/ (max (elem-get cuts (+ (* i 4) 3)) 0.0) nu)))))
	;worn, and rough at two scales, so it is ragged even far off: the
	;noise at its face that way, taken off as far in as it was off the
	;box of it before, how far along the way a unit of that box is
	(defq k (length (/ u (vec3 wide high deep))) face (* u far))
	(setq far (max 0.0 (- far (/ (+ (* slab_wear (noise3 (+ (* face wear_scale) seed)))
		(* slab_grit (noise3 (+ (* face grit_scale) seed)))) k))))
	;inside the cube it is made in, and inside what a grid of 11 each way
	;marches of it, so it is closed, never cut open by the edge of its
	;grid; and how far past where the stone ends along the
	;way, as far out as its box
	(setq far (min far (/ slab_inside (max (abs ux) (max (abs uy) (abs uz))))))
	(* (- s far) k))
