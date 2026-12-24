;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Walking a level: the player a ball of a world of lib/physics, the lines it
; may not pass its fixed things, each a box stood along its line, and the
; floor under it the floor of the sector its place is in, the leaf of the
; level's bsp it is over, lib/math/bsp.inc.
;
; The ball is as wide as the player and as high as from a step it may
; climb to the least room over its head, so a box of a line meets it only
; where the line is in the way: a line of one side, or one flagged so, all
; of it, a step up higher than it may climb, the floors between, and a
; ceiling lower than it may pass under, the ceilings between. The world
; bounces it off them as it moves, and it slides along.
;
; The ball's height is the app's, not the world's: put each step where it
; stands, on the floor under it, or falling to it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/bsp.inc")
(import "lib/consts/numbers.inc")
(import "./level.inc")

;module
(env-push)

;what a body is: the player; a wall, the boxes of a line, which shots
;and sight meet; a fence, a line flagged to keep the player out, seen and
;shot through; or a thing, what moves or stands in the way, which shots
;meet and sight does not, as the game had it
(bits +walk_type 0 (bit player wall fence thing))

;a walk, (walk-make), and what moves in it: its body, a thing of the world,
;and its velocity of the map
(enums +walk_state 0
	(enum world player floor fall level leaf_sectors sector_lines bodies runners))
(enums +runner 0
	(enum body vx vy))

;what a fixed body meets, the player and things, two bodies meeting only
;if each is of a type the other's mask has; and what a shot meets
(defq +walk_meets (logior +walk_type_player +walk_type_thing)
	+walk_shot_meets (logior +walk_type_wall +walk_type_thing)
	;what a missile of one that moves meets, walls, the player and the
	;others that move
	+walk_missile_meets (logior +walk_type_wall +walk_type_player +walk_type_thing))

;the player: as wide as it is, the step it climbs, the least room it
;needs, so the ball's middle over the floor and how far it reaches, and
;its eye over the floor; how fast it falls;
;how thin a wall's box is; the world's cell; and the most it goes in one
;step of the world, so far short of its reach that it is never pushed
;past the middle of a wall's box, and so out of its far side
(defq +walk_radius 16 +walk_step 24 +walk_room 56 +walk_eye (n2d 41)
	+walk_fall (n2d 1000) +walk_thin +double_1 +walk_cell (n2d 128)
	+walk_stride (n2d 4))

(defq +walk_middle (n2d (/ (+ +walk_step +walk_room) 2)) +walk_reach (n2d (/ (- +walk_room +walk_step) 2)))

(defun walk-box (world group ax ay bx by z0 z1 &optional type)
	; (walk-box world group ax ay bx by z0 z1 [type])
	;a wall the ball may not pass, along a to b of the map, from z0 up to
	;z1: a box stood along the line, turned to it, its long way across x,
	;fixed in a group, of a type, +walk_type_wall if not said
	(when (< z0 z1)
		(defq dx (- bx ax) dy (- by ay) len (sqrt (+ (* dx dx) (* dy dy))))
		(when (> len +double_0)
			(defq ux (/ dx len) uy (/ dy len))
			(. world :fix group :wall
				(doubles (* (+ ax bx) +double_1/2) (* (n2d (+ z0 z1)) +double_1/2) (neg (* (+ ay by) +double_1/2)))
				(list :box (* len +double_1/2) (n2d (/ (- z1 z0) 2)) +walk_thin)
				:turn (quat-axes-turn (doubles ux +double_0 (neg uy)) (doubles +double_0 +double_1 +double_0)
					(doubles uy +double_0 ux))
				:type (ifn type +walk_type_wall) :mask +walk_meets))))

(defun walk-line (world level line group)
	; (walk-line world level line group)
	;the boxes of a line in the way, in a group, as its sectors are now
	(bind '(lines sides sectors corners) (gather level :lines :sides :sectors :corners))
	(defq at (* line +linedef_size) v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2)))
		flags (elem-get lines (+ at +linedef_flags)) right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left))
		ax (elem-get corners v1) ay (elem-get corners (inc v1))
		bx (elem-get corners v2) by (elem-get corners (inc v2)))
	(cond
		((or (>= right (length sides)) (>= left (length sides)))
			(defq front (elem-get sectors (elem-get (elem-get sides (if (< right (length sides)) right left)) +sidedef_sector)))
			(walk-box world group ax ay bx by (elem-get front +sectordef_floor) (elem-get front +sectordef_ceiling)))
		(:t (bind '(f0 c0 &ignore) (elem-get sectors (elem-get (elem-get sides right) +sidedef_sector)))
			(bind '(f1 c1 &ignore) (elem-get sectors (elem-get (elem-get sides left) +sidedef_sector)))
			;flagged to keep the player out, a fence over the open part of it
			(if (bits? flags +lineflag_blocks)
				(walk-box world group ax ay bx by (max f0 f1) (min c0 c1) +walk_type_fence))
			(cond
				;no room to pass at all
				((< (- (min c0 c1) (max f0 f1)) +walk_room)
					(walk-box world group ax ay bx by (min f0 f1) (max c0 c1)))
				(:t (if (> (abs (- f0 f1)) +walk_step)
						(walk-box world group ax ay bx by (min f0 f1) (max f0 f1)))
					(if (/= c0 c1)
						(walk-box world group ax ay bx by (min c0 c1) (max c0 c1))))))))

(defun walk-lines (level moving)
	; (walk-lines level moving) -> (lines ...)
	;of each sector the lines of it, those of a sector that may move, by
	;moving; others none
	(bind '(lines sides) (gather level :lines :sides))
	(defq out (map (lambda (&ignore) (list)) moving))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) line (!))
			(each (lambda (side)
					(and (< side (length sides)) (/= 0 (elem-get moving (defq s (elem-get (elem-get sides side) +sidedef_sector))))
						(not (find line (elem-get out s))) (push (elem-get out s) line)))
				(list (elem-get lines (+ at +linedef_right)) (elem-get lines (+ at +linedef_left)))))
		'() 0 (/ (length lines) +linedef_size))
	out)

(defun walk-walls (world level sector_lines)
	; (walk-walls world level sector_lines)
	;the boxes of every line in the way: one of a sector that may move
	;in a group of its own, its number, to be fixed again as it moves,
	;the rest in the one group
	(defq own (Fset 101))
	(each (lambda (lines) (each (# (. own :insert %0)) lines)) sector_lines)
	(each! (lambda ()
			(walk-line world level (!) (if (. own :find (!)) (!) :walls)))
		'() 0 (/ (length (. level :find :lines)) +linedef_size)))

(defun walk-moved (walk sectors)
	; (walk-moved walk sectors)
	;the boxes of the lines of sectors that have moved fixed again
	(enum-bind +walk_state walk world level sector_lines)
	(defq done (Fset 31))
	(each (lambda (s)
			(each (lambda (line)
					(unless (. done :find line)
						(. done :insert line)
						(. world :unfix line)
						(walk-line world level line line)))
				(elem-get sector_lines s)))
		sectors))

(defun walk-ground (level leaf_sectors x y)
	; (walk-ground level leaf_sectors x y) -> double
	;the floor under a place of the map, x and y doubles
	(n2d (elem-get (elem-get (. level :find :sectors)
		(elem-get leaf_sectors (bsp-leaf (. level :find :bsp) x y))) +sectordef_floor)))

(defun walk-group (thing)
	; (walk-group thing) -> num
	;the group a thing is fixed in, its own, under 0, as no line's is
	(- -1 thing))

(defun walk-things (world level leaf_sectors things)
	; (walk-things world level leaf_sectors things) -> Fmap
	;each thing that stands in the way a ball as far round as it, at the
	;height of the player's, fixed in a group of its own, (bake-things);
	;of each the number of its body to its own, of things
	(defq out (Fmap 31))
	(each (lambda (thing)
			(enum-bind +baked_thing thing x y radius)
			(when (> radius 0)
				(defq x (n2d x) y (n2d y))
				(. out :insert (. world :fix (walk-group (!)) :thing
					(doubles x (+ (walk-ground level leaf_sectors x y) +walk_middle) (neg y))
					(list :sphere (n2d radius)) :type +walk_type_thing :mask +walk_meets) (!))))
		things)
	out)

(defun walk-make (level leaf_sectors moving things x y)
	; (walk-make level leaf_sectors moving things x y) -> walk
	;a level's world, its things that stand in the way of (bake-things),
	;and the player in it, standing at x y of the map,
	;doubles: (world player floor fall level leaf_sectors sector_lines
	;bodies runners), floor the height it stands at and fall how fast it
	;is falling, of each sector that may move, by moving, its lines,
	;bodies of (walk-things), and runners, of each thing that moves now,
	;(walk-wake), its body's thing in the world and its velocity of the
	;map, (thing vx vy)
	(defq world (Physics :nil +walk_cell) z (walk-ground level leaf_sectors x y)
		sector_lines (walk-lines level moving))
	(walk-walls world level sector_lines)
	(defq bodies (walk-things world level leaf_sectors things)
		player (. world :add :player (doubles x (+ z +walk_middle) (neg y))
			(list :sphere +walk_reach) :bounce +double_0 :grind +double_0 :type +walk_type_player))
	(list world player z +double_0 level leaf_sectors sector_lines bodies (Fmap 7)))

(defun walk-shot (walk from way far)
	; (walk-shot walk from way far) -> :nil | (thing along)
	;what a shot from a place of the world, a way of length 1, meets first,
	;no further than far, and how far along: a thing by its number of
	;(bake-things), or :nil for a wall; :nil if it meets nothing
	(enum-bind +walk_state walk world bodies)
	;the Collide's own, its body's number: the world's says :fixed of any
	;fixed thing
	(when (defq hit (. (. world :collide) :cast from way far +double_0 +walk_shot_meets))
		(bind '(body along) hit)
		(list (. bodies :find body) along)))

(defun walk-missile (walk from way far)
	; (walk-missile walk from way far) -> :nil | (what along)
	;what a missile of one that moves, from a place of the world its way,
	;of length 1, meets first, no further than far, and how far along:
	;:player, a thing by its number, or :wall; :nil if it meets nothing
	(enum-bind +walk_state walk world player bodies)
	(when (defq hit (. (. world :collide) :cast from way far +double_0 +walk_missile_meets))
		(bind '(body along) hit)
		(list (cond ((= body (. world :body player)) :player) ((. bodies :find body)) (:wall)) along)))

(defun walk-gone (walk thing)
	; (walk-gone walk thing)
	;a thing no longer in the way, fixed or moving
	(enum-bind +walk_state walk world bodies runners)
	(cond
		((defq run (. runners :find thing))
			(defq body (elem-get run +runner_body))
			(. bodies :erase (. world :body body))
			(. world :remove body)
			(. runners :erase thing))
		((. world :unfix (walk-group thing)))))

(defun walk-place (walk x y)
	; (walk-place walk x y) -> eye
	;the player put at x y of the map, still, on the floor there; where its
	;eye is, of the world
	(enum-bind +walk_state walk world player level leaf_sectors)
	(defq mover (. world :mover) at (. mover :place player) v (. mover :vel player)
		floor (walk-ground level leaf_sectors x y))
	(elem-set at 0 x)
	(elem-set at 1 (+ floor +walk_middle))
	(elem-set at 2 (neg y))
	(each (# (elem-set v %0 +double_0)) '(0 1 2))
	(elem-set walk +walk_state_floor floor)
	(elem-set walk +walk_state_fall +double_0)
	(doubles x (+ floor +walk_eye) (neg y)))

(defun walk-run-place (walk thing x y)
	; (walk-run-place walk thing x y)
	;a thing that moves put at x y of the map, still, on the floor there,
	;as a teleport sends it
	(enum-bind +walk_state walk world level leaf_sectors runners)
	(when (defq run (. runners :find thing))
		(defq mover (. world :mover) body (elem-get run +runner_body)
			at (. mover :place body) v (. mover :vel body))
		(elem-set at 0 x)
		(elem-set at 1 (+ (walk-ground level leaf_sectors x y) +walk_middle))
		(elem-set at 2 (neg y))
		(each (# (elem-set v %0 +double_0)) '(0 1 2))))

(defun walk-wake (walk thing x y)
	; (walk-wake walk thing x y)
	;a thing that stood in the way, fixed, made one that moves, standing at
	;x y of the map: a ball as the player's, so the same lines are in its
	;way, met by the player and a shot as before, (walk-shot)
	(enum-bind +walk_state walk world level leaf_sectors bodies runners)
	(. world :unfix (walk-group thing))
	(defq at (. world :add :runner (doubles x (+ (walk-ground level leaf_sectors x y) +walk_middle) (neg y))
		(list :sphere +walk_reach) :bounce +double_0 :grind +double_0 :type +walk_type_thing))
	(. bodies :insert (. world :body at) thing)
	(. runners :insert thing (list at +double_0 +double_0)))

(defun walk-run (walk thing vx vy)
	; (walk-run walk thing vx vy)
	;the velocity of the map a thing that moves would go at
	(when (defq run (. (elem-get walk +walk_state_runners) :find thing))
		(elem-set run +runner_vx vx)
		(elem-set run +runner_vy vy)))

(defun walk-at (walk &optional thing)
	; (walk-at walk [thing]) -> :nil | doubles
	;where the middle of a thing that moves is in the world, or the player's
	(enum-bind +walk_state walk world player runners)
	(if thing
		(if (defq run (. runners :find thing)) (. (. world :mover) :place (elem-get run +runner_body)))
		(. (. world :mover) :place player)))

(defun walk-sees (walk from to)
	; (walk-sees walk from to) -> :t | :nil
	;no wall between two places, a line from the one all the way to the
	;other: a thing, what moves or stands in the way, hides nothing, a door
	;shut, a wall, does
	(defq way (nums-sub to from) far (sqrt (nums-dot way way)))
	(or (<= far +double_0)
		(not (. (. (elem-get walk +walk_state_world) :collide) :cast from (nums-scale way (recip far)) far +double_0 +walk_type_wall))))

(defun walk-step (walk vx vy dt)
	; (walk-step walk vx vy dt) -> eye
	;the player moved by a velocity of the map for a time, bounced off what
	;is in its way, in steps of no more than +walk_stride each, then on the
	;floor under it, or falling to it; where its eye is, of the world
	(enum-bind +walk_state walk world player floor fall level leaf_sectors runners)
	(defq mover (. world :mover) drift (. mover :vel player)
		fast (sqrt (+ (* vx vx) (* vy vy))))
	(. runners :each (lambda (& (& rx ry)) (setq fast (max fast (sqrt (+ (* rx rx) (* ry ry)))))))
	(defq steps (max 1 (n2i (ceil (/ (* fast dt) +walk_stride)))) part (/ dt (n2d steps)))
	(times steps
		(elem-set drift 0 vx)
		(elem-set drift 1 +double_0)
		(elem-set drift 2 (neg vy))
		(. runners :each (lambda (& (at rx ry))
			(defq v (. mover :vel at))
			(elem-set v 0 rx)
			(elem-set v 1 +double_0)
			(elem-set v 2 (neg ry))))
		(. world :step part))
	;each that moves on the floor under it
	(. runners :each (lambda (& run)
		(defq p (. mover :place (elem-get run +runner_body)))
		(elem-set p 1 (+ (walk-ground level leaf_sectors (first p) (neg (third p))) +walk_middle))))
	(defq at (. mover :place player) ground (walk-ground level leaf_sectors (first at) (neg (third at))))
	(cond
		((>= ground floor) (setq floor ground fall +double_0))
		(:t (setq fall (+ fall (* +walk_fall dt)) floor (max ground (- floor (* fall dt))))))
	(elem-set at 1 (+ floor +walk_middle))
	(elem-set walk +walk_state_floor floor)
	(elem-set walk +walk_state_fall fall)
	(doubles (first at) (+ floor +walk_eye) (third at)))

;module
(export-symbols '(walk-make walk-step walk-moved walk-ground walk-shot walk-gone walk-wake walk-run walk-at
	walk-sees walk-place walk-run-place walk-missile))
(env-pop)
