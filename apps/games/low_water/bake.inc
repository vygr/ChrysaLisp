;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A sector, plan.inc, baked into what is drawn of it: a mesh of each block
; of +bake_block tiles each way, so each is lit by the lamps nearest it and
; passed over when it is not seen, and one of its gate, that moves.
;
; Its floors, walls and ceilings are the faces between a tile and the one
; beside it, where the one is higher, or solid, and the other is not. What
; stands in it is lib/mesh's: the hulls of its crates, controls and lamps,
; its pipes, rails, ribs and beams members, its hatches turned on a lathe.
; What goes where is worked out of the plan: pipes along a wall under the
; ceiling, a rail where a walkway ends, a beam over each row of a hall.
;
; The job and the answer of the child that does it, bake_child.lisp, are
; here too: a sector's name, and its blocks as (tree-save) keeps them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")
(import "./plan.inc")
(import "./kinds.inc")

;a vertex: its place, its normal, what it is of, +stuff, and how far along
;a member it is
(enums +bake_vert +solid_bare_size (enum kind along))

;a mesh of a sector: the middle of it, its box, and its vertices, a floats
(enums +block 0 (enum tiles lo hi verts))

(structure +bake_ask +job_size (offset name))
(structure +bake_told +job_reply_size (offset blocks))

;how many tiles each way a block is
(defq +bake_block 2)

;module
(env-push)

;up and down, and the corners of a tile in turn from its middle
(defq +up (doubles 0d 1d 0d) +down (doubles 0d -1d 0d) +corner_x (doubles 1.5d 1.5d -1.5d -1.5d) +corner_z (doubles 1.5d -1.5d -1.5d 1.5d))

(defun made-of (stuff)
	; (made-of stuff) -> doubles
	;what a vertex of something has after its normal
	(doubles (n2d stuff) 0d))

(defun member-of (along d kind)
	;of a member, the same with how far along it is
	(doubles kind along))

(defun bake-quad (s a b c d normal stuff)
	; (bake-quad s a b c d normal stuff)
	(defq attrs (made-of stuff))
	(solid-face s a b c d normal normal attrs attrs attrs attrs))

(defun bar (s from to wide deep stuff)
	; (bar s from to wide deep stuff)
	(member-box s from to wide deep +up (n2d stuff) (const member-of)))

(defun tube (s from to radius stuff)
	; (tube s from to radius stuff)
	(member-tube s from to radius 8 +up (n2d stuff) (const member-of)))

(defun block (s put wide deep high stuff &optional lift lean)
	; (block s put wide deep high stuff [lift lean])
	;a block with its edges cut off, so wide and deep either way of where
	;(put x y out) has it, lifted off the floor, its top leaning in by so
	;much at the front: its eight corners each end, (solid-hull)'s, placed
	;in the caller's scope, (callback), as a put that calls the caller's own
	;put would else find itself, and call itself till the stack is gone
	(setd lift 0d lean 0d)
	(defq caller (penv) cut 0.04d top (+ lift high) rings (map (lambda ((out high))
		(map (lambda ((x y)) (callback put caller x y out))
			(list (list (- cut wide) lift) (list (- wide cut) lift) (list wide (+ lift cut)) (list wide (- high cut))
				(list (- wide cut) high) (list (- cut wide) high) (list (neg wide) (- high cut)) (list (neg wide) (+ lift cut)))))
		(list (list (neg deep) top) (list deep (- top lean)))))
	(solid-loft s rings (made-of stuff)))

;;;;;;;
; tiles
;;;;;;;

(defun side-at (side x y out)
	; (side-at (cx cz dx dz) x y out) -> doubles
	;a place by the side of a tile, its middle cx cz and the way to the
	;side dx dz: x along it, y up, and so far out from it into the tile
	(bind '(cx cz dx dz) side)
	(defq in (- +tile_half out))
	(doubles (- (+ cx (* dx in)) (* dz x)) y (+ cz (* dz in) (* dx x))))

(defun find-tile (tile tiles)
	; (find-tile (column row) tiles) -> :t | :nil
	(some (lambda ((c r)) (and (= c (first tile)) (= r (second tile)))) tiles))

(defun bake-side (s side floor_y ceil_y)
	; (bake-side s side floor_y ceil_y)
	;what is on a wall: a rib at its end, a kerb along its foot, and along
	;those to the one hand pipes under the ceiling, on brackets
	(bind '(& & dx dz) side)
	(defq end +tile_half at (lambda (x y out) (side-at side x y out)))
	(bar s (at (neg end) floor_y 0.06d) (at (neg end) ceil_y 0.06d) 0.22d 0.22d +stuff_paint)
	(bar s (at (neg end) (+ floor_y 0.08d) 0.05d) (at end (+ floor_y 0.08d) 0.05d) 0.1d 0.16d +stuff_steel)
	(and (> (- ceil_y floor_y) 3d) (or (> dz 0d) (< dx 0d))
		(each (lambda ((under out radius stuff))
				(defq y (- ceil_y under) ring (* radius 1.35d))
				(tube s (at (neg end) y out) (at end y out) radius stuff)
				;the collar where two lengths of it join
				(tube s (at -0.08d y out) (at 0.08d y out) ring +stuff_steel)
				(bar s (at 1d y 0d) (at 1d y out) 0.05d (* radius 2d) +stuff_steel))
			(list (list 0.45d 0.28d 0.13d +stuff_pipe) (list 0.78d 0.2d 0.06d +stuff_paint)
				(list 0.95d 0.2d 0.045d +stuff_pipe)))))

(defun bake-rail (s side y)
	; (bake-rail s side y)
	;a rail along the edge of a walkway, and a stripe along its lip
	(defq end +tile_half in 0.08d at (lambda (x high) (side-at side x (+ y high) in)))
	(each (# (tube s (at %0 0d) (at %0 1d) 0.03d +stuff_paint)) (list -1.45d 0d 1.45d))
	(tube s (at (neg end) 1d) (at end 1d) 0.035d +stuff_hazard)
	(tube s (at (neg end) 0.5d) (at end 0.5d) 0.025d +stuff_paint)
	(bar s (at (neg end) 0.05d) (at end 0.05d) 0.04d 0.1d +stuff_steel))

(defun bake-tile (s plan column row pool)
	; (bake-tile s plan column row pool)
	;the floor and the ceiling of a tile, and what of its sides is solid,
	;higher than its floor or lower than its ceiling; a pool's floor is
	;water, a little under the floor round it.
	(bind '(cx cz) (plan-at column row))
	(defq floor_y (plan-floor plan column row) ceil_y (plan-ceil plan column row)
		top (if pool (- floor_y 0.07d) floor_y)
		flat (lambda (y) (map (lambda (x z) (doubles (+ cx x) y (+ cz z))) +corner_x +corner_z)))
	(bind '(a b c d) (flat top))
	(bake-quad s a b c d +up (cond (pool +stuff_water) ((> floor_y 0d) +stuff_walkway) (+stuff_floor)))
	(bind '(a b c d) (flat ceil_y))
	(bake-quad s a b c d +down +stuff_ceiling)
	(each (lambda ((dc dr))
			(defq c (+ column dc) r (+ row dr) solid (plan-solid? plan c r)
				side (list cx cz (n2d dc) (n2d (neg dr))) out (doubles (n2d (neg dc)) 0d (n2d dr))
				upright (lambda (lo hi stuff)
					(if (> (- hi lo) 0.001d) (bake-quad s (side-at side (neg +tile_half) lo 0d) (side-at side +tile_half lo 0d)
						(side-at side +tile_half hi 0d) (side-at side (neg +tile_half) hi 0d) out stuff))))
			(cond
				(solid (upright top ceil_y +stuff_wall) (bake-side s side floor_y ceil_y))
				(:t (defq beyond (plan-floor plan c r))
					(upright floor_y beyond +stuff_walkway)
					(and pool (not (find-tile (list c r) (elem-get plan +plan_pools))) (upright top floor_y +stuff_steel))
					(upright (plan-ceil plan c r) ceil_y +stuff_wall)
					(if (> (- floor_y beyond) +step_high) (bake-rail s side floor_y)))))
		+ways))

;;;;;;;;;;;;;
; what stands
;;;;;;;;;;;;;

(defun bake-beams (s plan column row)
	; (bake-beams s plan column row)
	;over a hall, a girder across the edge of each tile with another of the
	;same height after it, a flange above and below a web
	(defq high (plan-ceil plan column row))
	(and (> high (+ +wall_high 1d)) (not (plan-solid? plan column (inc row)))
		(< (abs (- high (plan-ceil plan column (inc row)))) 0.01d)
		(progn
			(bind '(x z) (plan-at column row))
			(each (lambda ((under wide deep))
					(defq y (- high under) z (- z +tile_half))
					(bar s (doubles (- x +tile_half) y z) (doubles (+ x +tile_half) y z) wide deep +stuff_paint))
				(list (list 0.03d 0.3d 0.06d) (list 0.25d 0.08d 0.4d) (list 0.47d 0.3d 0.06d))))))

(defun bake-crate (s tile)
	; (bake-crate s (column row))
	;a crate, banded, on two runners
	(bind '(x z) (apply plan-at tile))
	(defq put (lambda (across y along) (doubles (+ x across) y (+ z along))) foot 0.1d
		wide (- +crate_wide 0.04d) deep (- +crate_deep 0.04d))
	(block s put wide deep (- +crate_high foot 0.03d) +stuff_paint foot)
	(each (# (bar s (put %0 (/ foot 2d) (neg deep)) (put %0 (/ foot 2d) deep) 0.16d foot +stuff_steel)
			(block s (lambda (across y along) (put (+ %0 across) y along)) 0.05d +crate_deep (- +crate_high foot) +stuff_steel foot))
		(list -0.6d 0.6d)))

(defun bake-control (s plan tile stuff)
	; (bake-control s plan (column row) stuff)
	;a control stood against the wall: a cabinet, a sloping desk, a screen,
	;and its conduit up the wall
	(bind '(cx cz) (apply plan-at tile))
	(defq side (cat (list cx cz) (plan-wall plan tile)) base (apply plan-floor (cat (list plan) tile))
		put (lambda (x y out) (side-at side x (+ base y) (+ out 0.3d))))
	(block s put 0.55d 0.28d 1.02d +stuff_paint)
	(block s (lambda (x y out) (put x y (+ out 0.06d))) 0.5d 0.3d 0.2d stuff 1d 0.1d)
	(block s (lambda (x y out) (put x y (- out 0.2d))) 0.48d 0.06d 0.62d +stuff_steel 1.12d)
	(block s (lambda (x y out) (put x y (- out 0.13d))) 0.42d 0.02d 0.5d +stuff_screen 1.18d)
	(tube s (side-at side 0.35d (+ base 1d) 0.06d) (side-at side 0.35d (+ base 2.3d) 0.06d) 0.035d +stuff_pipe))

(defun bake-hatch (s plan tile)
	; (bake-hatch s plan (column row))
	;a round hatch in the wall beside a tile, its rim, its door and the wheel
	;on it, turned about the way through the wall
	(bind '(cx cz) (apply plan-at tile))
	(defq way (plan-wall plan tile) side (cat (list cx cz) way) base (apply plan-floor (cat (list plan) tile))
		axis (if (/= (first way) 0d) 0 2) high 1.25d
		turned (lambda (radius out thick stuff sides)
			(solid-turned s sides axis (side-at side 0d (+ base high) out)
				(list (list 0d (neg thick)) (list radius (neg thick)) (list radius thick) (list 0d thick)) (made-of stuff))))
	(turned 1.2d 0.06d 0.07d +stuff_hazard 24)
	(turned 1.05d 0.1d 0.09d +stuff_paint 24)
	(turned 0.62d 0.16d 0.07d +stuff_steel 20)
	(turned 0.1d 0.28d 0.07d +stuff_steel 10)
	(times 3
		(defq a (/ (* +double_pi (n2d (!))) 3d) x (* 0.4d (cos a)) y (* 0.4d (sin a)))
		(tube s (side-at side (neg x) (+ base (- high y)) 0.34d) (side-at side x (+ base high y) 0.34d) 0.025d +stuff_hazard)))

(defun bake-lamp (s plan tile)
	; (bake-lamp s plan (column row))
	;a lamp hung from the ceiling on two rods: its case and its tube
	(bind '(x y z) (plan-lamp-at plan tile))
	(defq over (apply plan-ceil (cat (list plan) tile)) put (lambda (along h across) (doubles (+ x along) (+ y h) (+ z across))))
	(block s put 0.8d 0.14d 0.1d +stuff_steel 0.06d)
	(block s put 0.72d 0.08d 0.06d +stuff_lamp)
	(each (# (tube s (put %0 0.14d 0d) (doubles (+ x %0) over z) 0.015d +stuff_steel)) (list -0.6d 0.6d)))

(defun bake-gateway (s tile)
	; (bake-gateway s (column row))
	;the posts of a gate and the lintel over it, which its door goes up behind
	(bind '(x z) (apply plan-at tile))
	(each (lambda (dz)
			(defq z (+ z dz))
			(each (# (bar s (doubles (+ x %0) 0d z) (doubles (+ x %0) +wall_high z) 0.24d 0.3d +stuff_hazard)) (list -1.38d 1.38d))
			(bar s (doubles (- x +tile_half) 3.05d z) (doubles (+ x +tile_half) 3.05d z) 0.24d 0.3d +stuff_hazard))
		(list -0.55d 0.55d)))

(defun bake-gate (s tile)
	; (bake-gate s (column row))
	;the gate's door, its ribs across it both sides, and the stripe of its foot
	(bind '(x z) (apply plan-at tile))
	(defq put (lambda (across y along) (doubles (+ x across) y (+ z along))))
	(block s put 1.27d 0.14d 2.88d +stuff_paint)
	(block s put 1.28d 0.17d 0.28d +stuff_hazard)
	(each (lambda (y)
			(each (# (bar s (put -1.26d y %0) (put 1.26d y %0) 0.12d 0.16d +stuff_steel)) (list -0.18d 0.18d)))
		(list 0.75d 1.4d 2.05d 2.7d)))

;;;;;;;;
; blocks
;;;;;;;;

(defun block-of (s tiles)
	; (block-of s tiles) -> block
	(bind '(lo hi) (solid-box s))
	(list tiles lo hi (nums-convert (solid-verts s) (floats))))

(defun bake-stands (s plan tile)
	; (bake-stands s plan tile)
	;what stands in a tile, hangs over it or is on its wall
	(enum-bind +plan plan start panel exit gate terminal crates lamps)
	(bake-beams s plan (first tile) (second tile))
	(if (find-tile tile crates) (bake-crate s tile))
	(if (find-tile tile lamps) (bake-lamp s plan tile))
	(if (find-tile tile (list gate)) (bake-gateway s tile))
	(if (find-tile tile (list start exit)) (bake-hatch s plan tile))
	(if (find-tile tile (list panel)) (bake-control s plan tile +stuff_hazard))
	(and terminal (find-tile tile (list terminal)) (bake-control s plan tile +stuff_steel)))

(defun bake-sector (plan)
	; (bake-sector plan) -> (block ...)
	;the gate's door first, then each block that has anything in it
	(enum-bind +plan plan columns gate pools)
	(defq tiles (list) blocks (Fmap 31) order (list) door (solid-make :t))
	(plan-each plan (lambda (column row) (push tiles (list column row))))
	(bake-gate door gate)
	(while (defq tile (pop tiles))
		(bind '(column row) tile)
		(defq key (+ (* (/ row +bake_block) columns) (/ column +bake_block)))
		(unless (defq found (. blocks :find key))
			(. blocks :insert key (setq found (list (solid-make :t) (list))))
			(push order found))
		(push (second found) tile)
		(bake-tile (first found) plan column row (find-tile tile pools))
		(bake-stands (first found) plan tile)
		(task-slice))
	;the door is lit by what is seen from either side of it, as from in it
	;nothing is
	(defq out (list (block-of door (filter (lambda ((column row)) (not (plan-solid? plan column row)))
		(map (lambda ((dc dr)) (list (+ (first gate) dc) (+ (second gate) dr))) +ways)))))
	(while (defq found (pop order))
		(push out (apply (const block-of) found)))
	out)

;module
(export-symbols '(bake-sector find-tile))
(env-pop)
