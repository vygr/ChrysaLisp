;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What moves in a level, set going by a line: used, a door's own, or a
; switch of a tag's sectors; walked over; or shot. A line's special number
; says which, as the map's format has them: what sets it going, once or
; every time; what moves; and how fast. Doors open and shut; lifts go down
; and back; floors go to a height of those round them, or by so much, some
; taking another's texture as they go; ceilings rise or come down; crushers
; and platforms go and come back till stopped; stairs rise a sector after
; another; lights change; and a line ends the level, or goes to its secret
; one. A door of a key opens only for the player holding a key of its
; colour, a switch of a key's door too.
;
; A door opens to 4 under the lowest ceiling round it, and shuts to its
; floor, opening again if the player is under it; a crusher does not. A
; sector's floor and ceiling are its own in the level, set as they move, so
; what is drawn and what is walked on are of the one height, bake.inc and
; walk.inc; a light too.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "./level.inc")

;module
(env-push)

;what a line does, by its number in +movers_specials; what moves
;of a level, (movers-make); and a move of a sector's floor or ceiling
(enums +special 0
	(enum how what speed))
(enums +mover_state 0
	(enum moves heard changed))
(enums +sector_move 0
	(enum part state goal speed wait back top pos kind sector after))

;the specials, by number: (how what speed), how :door its own door used, :use
;a switch, :use1 once, :walk crossed, :walk1 once, :shoot shot, :shoot1
;once; speed a quarter of the map's units a tic
(defq +movers_specials (pmap
	;doors
	;the donut, a pillar down and the ring round it up, at half a floor's
	9 '(:use1 :donut 2)
	1 '(:door :open_shut 8) 26 '(:door :open_shut 8) 27 '(:door :open_shut 8) 28 '(:door :open_shut 8)
	31 '(:door :open 8) 32 '(:door :open 8) 33 '(:door :open 8) 34 '(:door :open 8)
	117 '(:door :open_shut 32) 118 '(:door :open 32)
	29 '(:use1 :open_shut 8) 50 '(:use1 :shut 8) 103 '(:use1 :open 8) 111 '(:use1 :open_shut 32)
	112 '(:use1 :open 32) 113 '(:use1 :shut 32)
	61 '(:use :open 8) 63 '(:use :open_shut 8) 42 '(:use :shut 8) 114 '(:use :open_shut 32)
	115 '(:use :open 32) 116 '(:use :shut 32)
	2 '(:walk1 :open 8) 3 '(:walk1 :shut 8) 4 '(:walk1 :open_shut 8) 108 '(:walk1 :open_shut 32)
	109 '(:walk1 :open 32) 110 '(:walk1 :shut 32) 16 '(:walk1 :shut_open 8)
	86 '(:walk :open 8) 90 '(:walk :open_shut 8) 75 '(:walk :shut 8) 105 '(:walk :open_shut 32)
	106 '(:walk :open 32) 107 '(:walk :shut 32) 76 '(:walk :shut_open 8)
	46 '(:shoot :open 8)
	;switches of a key's doors
	99 '(:use :open 32) 133 '(:use1 :open 32) 134 '(:use :open 32) 135 '(:use1 :open 32)
	136 '(:use :open 32) 137 '(:use1 :open 32)
	;lifts and platforms
	10 '(:walk1 :lift 16) 88 '(:walk :lift 16) 21 '(:use1 :lift 16) 62 '(:use :lift 16)
	121 '(:walk1 :lift 32) 120 '(:walk :lift 32) 122 '(:use1 :lift 32) 123 '(:use :lift 32)
	53 '(:walk1 :perpetual 4) 87 '(:walk :perpetual 4) 54 '(:walk1 :stop 0) 89 '(:walk :stop 0)
	;teleports
	39 '(:walk1 :teleport 0) 97 '(:walk :teleport 0)
	;floors
	5 '(:walk1 :floor_ceiling 4) 91 '(:walk :floor_ceiling 4) 101 '(:use1 :floor_ceiling 4) 64 '(:use :floor_ceiling 4)
	24 '(:shoot1 :floor_ceiling 4)
	56 '(:walk1 :floor_ceiling8 4) 94 '(:walk :floor_ceiling8 4) 55 '(:use1 :floor_ceiling8 4) 65 '(:use :floor_ceiling8 4)
	18 '(:use1 :floor_next 4) 69 '(:use :floor_next 4) 119 '(:walk1 :floor_next 4) 128 '(:walk :floor_next 4)
	130 '(:walk1 :floor_next 16) 131 '(:use1 :floor_next 16) 129 '(:walk :floor_next 16) 132 '(:use :floor_next 16)
	20 '(:use1 :floor_next_tex 2) 68 '(:use :floor_next_tex 2) 22 '(:walk1 :floor_next_tex 2) 95 '(:walk :floor_next_tex 2)
	47 '(:shoot1 :floor_next_tex 2)
	19 '(:walk1 :floor_highest 4) 83 '(:walk :floor_highest 4) 102 '(:use1 :floor_highest 4) 45 '(:use :floor_highest 4)
	36 '(:walk1 :floor_highest8 16) 98 '(:walk :floor_highest8 16) 71 '(:use1 :floor_highest8 16) 70 '(:use :floor_highest8 16)
	38 '(:walk1 :floor_lowest 4) 82 '(:walk :floor_lowest 4) 23 '(:use1 :floor_lowest 4) 60 '(:use :floor_lowest 4)
	37 '(:walk1 :floor_lowest_tex 4) 84 '(:walk :floor_lowest_tex 4)
	58 '(:walk1 :floor_24 4) 92 '(:walk :floor_24 4)
	15 '(:use1 :floor_24_tex 2) 66 '(:use :floor_24_tex 2) 59 '(:walk1 :floor_24_tex 2) 93 '(:walk :floor_24_tex 2)
	14 '(:use1 :floor_32_tex 2) 67 '(:use :floor_32_tex 2)
	140 '(:use1 :floor_512 4)
	;ceilings and crushers
	40 '(:walk1 :ceil_highest 4)
	41 '(:use1 :ceil_floor 4) 43 '(:use :ceil_floor 4) 44 '(:walk1 :ceil_floor8 4) 72 '(:walk :ceil_floor8 4)
	6 '(:walk1 :crush 8) 77 '(:walk :crush 8) 25 '(:walk1 :crush 4) 73 '(:walk :crush 4) 141 '(:walk1 :crush 4)
	49 '(:use1 :crush 4) 57 '(:walk1 :crush_stop 0) 74 '(:walk :crush_stop 0)
	;stairs
	8 '(:walk1 :stairs8 1) 7 '(:use1 :stairs8 1) 100 '(:walk1 :stairs16 16) 127 '(:use1 :stairs16 16)
	;lights
	12 '(:walk1 :light_most 0) 80 '(:walk :light_most 0) 104 '(:walk1 :light_least 0)
	13 '(:walk1 :light_full 0) 81 '(:walk :light_full 0) 138 '(:use :light_full 0)
	35 '(:walk1 :light_dark 0) 79 '(:walk :light_dark 0) 139 '(:use :light_dark 0)
	;exits
	11 '(:use1 :exit 0) 52 '(:walk1 :exit 0) 51 '(:use1 :secret 0) 124 '(:walk1 :secret 0)))

;a second's tics, the speed of a door that is not fast, how long a door
;stays open, a lift down, a platform at an end and a door of 16 shut, how
;far under the ceiling round it a door opens, how far a use reaches, the
;least room under a door the player fits in, how near its floor a crusher
;comes, the light of full and of dark
(defq +movers_tics (n2d 35) +movers_door_speed (n2d 70) +movers_door_wait (n2d 4.3) +movers_lift_wait +double_3
	+movers_shut_wait (n2d 30) +movers_door_gap 4 +movers_reach (n2d 64) +movers_room 56 +movers_crush_gap 8
	+movers_light_full 255 +movers_light_dark 35
	;the doors of a key and its switches, by their specials, and its colour
	+movers_keys (pmap 26 :blue 27 :yellow 28 :red 32 :blue 33 :red 34 :yellow
		99 :blue 133 :blue 134 :red 135 :red 136 :yellow 137 :yellow))

(defun movers-special (special)
	; (movers-special special) -> :nil | (how what speed)
	(pfind +movers_specials special))

(defun movers-key (sector part)
	; (movers-key sector part) -> num
	;what a move of a sector's floor or its ceiling is kept by
	(+ (* sector 2) part))

(defun movers-tagged (sectors tag)
	; (movers-tagged sectors tag) -> (sector ...)
	(defq out (list))
	(each (lambda (sector) (if (= (elem-get sector +sectordef_tag) tag) (push out (!)))) sectors)
	out)

(defun movers-round (level sector)
	; (movers-round level sector) -> (sector ...)
	;the sectors next to one, across its lines of two sides
	(bind '(lines sides) (gather level :lines :sides))
	(defq out (list))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left)))
			(when (and (< right (length sides)) (< left (length sides)))
				(defq a (elem-get (elem-get sides right) +sidedef_sector) b (elem-get (elem-get sides left) +sidedef_sector))
				(cond
					((= a sector) (push out b))
					((= b sector) (push out a)))))
		'() 0 (/ (length lines) +linedef_size))
	out)

(defun movers-stairs (level sector step)
	; (movers-stairs level sector step) -> ((sector height) ...)
	;the stairs a sector starts, as the game built them: it rises by step,
	;then the sector behind a line of two sides it is the front of, of the
	;same floor, by step more, and so on, none twice
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq flat (elem-get (elem-get sectors sector) +sectordef_floor_flat) height (+ (elem-get (elem-get sectors sector) +sectordef_floor) step)
		out (list (list sector height)) going :t)
	(while going
		(defq next :nil k 0 n (/ (length lines) +linedef_size))
		(while (and (not next) (< k n))
			(defq at (* k +linedef_size) right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left)))
			(and (bits? (elem-get lines (+ at +linedef_flags)) +lineflag_two_sided)
				(< right (length sides)) (< left (length sides))
				(= (elem-get (elem-get sides right) +sidedef_sector) sector)
				(defq back (elem-get (elem-get sides left) +sidedef_sector))
				(eql (elem-get (elem-get sectors back) +sectordef_floor_flat) flat)
				(not (some (# (= (first %0) back)) out))
				(setq next back))
			(setq k (inc k)))
		(cond
			(next (setq sector next height (+ height step))
				(push out (list sector height)))
			((setq going :nil))))
	out)

(defun movers-donut (level sector)
	; (movers-donut level sector) -> :nil | (ring outside)
	;of a donut's pillar, the ring across its first line of two sides, and
	;the sector across the ring's first such line that is not the pillar
	;nor the ring, as the game found them
	(and (defq ring (first (movers-round level sector)))
		(defq outside (some (# (and (/= %0 sector) (/= %0 ring) %0)) (movers-round level ring)))
		(list ring outside)))

(defun movers-targets (level line)
	; (movers-targets level line) -> (sector ...)
	;the sectors a line sets going: a door's own, behind it, else those of
	;its tag
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq at (* line +linedef_size) left (elem-get lines (+ at +linedef_left)))
	(cond
		((not (defq special (movers-special (elem-get lines (+ at +linedef_special))))) '())
		((eql (elem-get special +special_how) :door)
			(if (< left (length sides)) (list (elem-get (elem-get sides left) +sidedef_sector)) '()))
		((= (defq tag (elem-get lines (+ at +linedef_tag))) 0) '())
		((movers-tagged sectors tag))))

(defun movers-sectors (level)
	; (movers-sectors level) -> nums
	;of each sector, 1 if any line may set it going, or change its light,
	;those of stairs it starts too, or a boss's death, its tag 666 or 667,
	;else 0
	(bind '(lines sectors) (gather level :lines :sectors))
	(defq out (fill (nums) (length sectors) 0))
	(each (# (if (within (elem-get %0 +sectordef_tag) +boss_tag +boss_tag_up) (elem-set out (!) 1))) sectors)
	(each! (lambda ()
			(defq special (movers-special (elem-get lines (+ (* (!) +linedef_size) +linedef_special))))
			(each (lambda (s)
					(elem-set out s 1)
					(if (find (elem-get special +special_what) '(:stairs8 :stairs16))
						(each (# (elem-set out (first %0) 1)) (movers-stairs level s 8)))
					(and (eql (elem-get special +special_what) :donut) (defq donut (movers-donut level s))
						(elem-set out (first donut) 1)))
				(movers-targets level (!))))
		'() 0 (/ (length lines) +linedef_size))
	out)

(defun movers-make ()
	; (movers-make) -> movers
	;nothing moving yet, nothing heard, nothing changed: (moves heard
	;changed), heard a list of what was done to be heard, (what sector),
	;what :door_open :door_shut :fast_open :fast_shut :lift_start :lift_stop
	;:switch :crush :exit :secret, the sector :nil for a switch, where the
	;player is; changed the sectors whose light changed; moves an Fmap of a
	;sector and its part, (movers-key), to its move, (part state
	;goal speed wait back top pos kind sector after): part the field of a
	;sector that moves, its floor or its ceiling; state :going to goal, or :waiting for so long; back the
	;height it goes to after, if it does; top the height a door opens to;
	;pos where it is, a double, the sector's height the whole number of it;
	;kind :once, :back, going back once, :perpetual and :crush, going and
	;coming back for ever; after :nil or (flat special) the floor takes as
	;it gets there
	(list (Fmap 31) (list) (list)))

(defun movers-heard (movers)
	; (movers-heard movers) -> ((what sector) ...)
	;what was done since last asked
	(defq heard (elem-get movers +mover_state_heard))
	(elem-set movers +mover_state_heard (list))
	heard)

(defun movers-hear (movers what sector)
	; (movers-hear movers what sector)
	(push (elem-get movers +mover_state_heard) (list what sector)))

(defun movers-move (movers sector part goal speed back top pos kind &optional wait after)
	; (movers-move movers sector part goal speed back top pos kind [wait after])
	(. (elem-get movers +mover_state_moves) :insert (movers-key sector part)
		(list part (if wait :waiting :going) goal speed (ifn wait +double_0) back top pos kind sector after)))

(defun movers-start (movers level sector what speed line)
	; (movers-start movers level sector what speed line)
	;a sector set going by a line, unless its part is already: speed a
	;quarter of the map's units a tic
	(defq sectors (. level :find :sectors) moves (elem-get movers +mover_state_moves)
		round (map (# (elem-get sectors %0)) (movers-round level sector))
		speed (/ (* (n2d speed) +movers_tics) +double_4) fast (> speed +movers_door_speed)
		s (elem-get sectors sector))
	(bind '(floor ceiling &ignore) s)
	(defq top (- (reduce (lambda (most r) (min most (elem-get r +sectordef_ceiling))) round 32767) +movers_door_gap)
		low (reduce (lambda (least r) (min least (elem-get r +sectordef_floor))) round floor)
		high (reduce (lambda (most r) (max most (elem-get r +sectordef_floor))) round -32768)
		ceil_low (reduce (lambda (least r) (min least (elem-get r +sectordef_ceiling))) round 32767)
		ceil_high (reduce (lambda (most r) (max most (elem-get r +sectordef_ceiling))) round ceiling)
		next (reduce (lambda (least r) (if (> (elem-get r +sectordef_floor) floor) (min least (elem-get r +sectordef_floor)) least)) round 32767)
		busy_floor (. moves :find (movers-key sector +sectordef_floor))
		busy_ceiling (. moves :find (movers-key sector +sectordef_ceiling)) front :nil)
	;the sector in front of the line, the right of it, of a texture taken
	(when line
		(bind '(lines sides) (gather level :lines :sides))
		(defq right (elem-get lines (+ (* line +linedef_size) +linedef_right)))
		(if (< right (length sides)) (setq front (elem-get sectors (elem-get (elem-get sides right) +sidedef_sector)))))
	(defq floor-to (lambda (goal &optional after)
		(when (and (not busy_floor) (/= goal floor))
			(movers-move movers sector +sectordef_floor goal speed :nil :nil (n2d floor) :once :nil after)
			(movers-hear movers :lift_start sector))))
	(defq take-flat (lambda ()
		(when front
			(elem-set s +sectordef_floor_flat (elem-get front +sectordef_floor_flat))
			(elem-set s +sectordef_special 0))))
	(cond
		((find what '(:open :open_shut))
			(when (and (not busy_ceiling) (> top ceiling))
				(movers-move movers sector +sectordef_ceiling top speed (if (eql what :open_shut) floor) top (n2d ceiling)
					(if (eql what :open_shut) :back :once))
				(movers-hear movers (if fast :fast_open :door_open) sector)))
		((find what '(:shut :shut_open))
			(when (and (not busy_ceiling) (> ceiling floor))
				(movers-move movers sector +sectordef_ceiling floor speed (if (eql what :shut_open) top) top (n2d ceiling)
					(if (eql what :shut_open) :back :once))
				(movers-hear movers (if fast :fast_shut :door_shut) sector)))
		((eql what :lift)
			(when (and (not busy_floor) (< low floor))
				(movers-move movers sector +sectordef_floor low speed floor :nil (n2d floor) :back)
				(movers-hear movers :lift_start sector)))
		((eql what :perpetual)
			(defq most (max high floor))
			(when (and (not busy_floor) (< low most))
				(movers-move movers sector +sectordef_floor (if (= floor low) most low) speed (if (= floor low) low most) :nil (n2d floor) :perpetual)
				(movers-hear movers :lift_start sector)))
		;the pillar down to the floor outside the ring, the ring up to it,
		;taking its floor's picture, its special none
		((eql what :donut)
			(when (and (not busy_floor) (defq donut (movers-donut level sector)))
				(bind '(ring outside) donut)
				(defq to (elem-get (elem-get sectors outside) +sectordef_floor) rs (elem-get sectors ring))
				(unless (. moves :find (movers-key ring +sectordef_floor))
					(movers-move movers ring +sectordef_floor to speed :nil :nil (n2d (elem-get rs +sectordef_floor)) :once :nil
						(list (elem-get (elem-get sectors outside) +sectordef_floor_flat) 0)))
				(movers-move movers sector +sectordef_floor to speed :nil :nil (n2d floor) :once)
				(movers-hear movers :lift_start sector)))
		((eql what :stop)
			(and busy_floor (eql (elem-get busy_floor +sector_move_kind) :perpetual)
				(. moves :erase (movers-key sector +sectordef_floor))))
		((eql what :floor_ceiling) (floor-to (min ceil_low ceiling)))
		((eql what :floor_ceiling8) (floor-to (- (min ceil_low ceiling) +movers_crush_gap)))
		((eql what :floor_next) (if (< next 32767) (floor-to next)))
		((eql what :floor_next_tex) (when (and (< next 32767) (not busy_floor)) (take-flat) (floor-to next)))
		((eql what :floor_highest) (if (> high -32768) (floor-to high)))
		((eql what :floor_highest8) (if (> high -32768) (floor-to (if (/= high floor) (+ high 8) high))))
		((eql what :floor_lowest) (floor-to low))
		((eql what :floor_lowest_tex)
			;the texture and the kind of the sector round it at that height
			(defq model (some (# (if (= (elem-get %0 +sectordef_floor) low) %0)) round))
			(floor-to low (if model (list (elem-get model +sectordef_floor_flat) (elem-get model +sectordef_special)))))
		((eql what :floor_24) (floor-to (+ floor 24)))
		((eql what :floor_24_tex) (unless busy_floor (take-flat) (floor-to (+ floor 24))))
		((eql what :floor_32_tex) (unless busy_floor (take-flat) (floor-to (+ floor 32))))
		((eql what :floor_512) (floor-to (+ floor 512)))
		((eql what :ceil_highest)
			(when (and (not busy_ceiling) (> ceil_high ceiling))
				(movers-move movers sector +sectordef_ceiling ceil_high speed :nil :nil (n2d ceiling) :once)
				(movers-hear movers :lift_start sector)))
		((find what '(:ceil_floor :ceil_floor8))
			(defq goal (if (eql what :ceil_floor) floor (+ floor +movers_crush_gap)))
			(when (and (not busy_ceiling) (> ceiling goal))
				(movers-move movers sector +sectordef_ceiling goal speed :nil :nil (n2d ceiling) :once)
				(movers-hear movers :lift_start sector)))
		((eql what :crush)
			(when (and (not busy_ceiling) (> ceiling (+ floor +movers_crush_gap)))
				(movers-move movers sector +sectordef_ceiling (+ floor +movers_crush_gap) speed ceiling ceiling (n2d ceiling) :crush)
				(movers-hear movers :lift_start sector)))
		((eql what :crush_stop)
			(and busy_ceiling (eql (elem-get busy_ceiling +sector_move_kind) :crush)
				(. moves :erase (movers-key sector +sectordef_ceiling))))
		((find what '(:stairs8 :stairs16))
			(each (lambda ((stair height))
					(unless (. moves :find (movers-key stair +sectordef_floor))
						(movers-move movers stair +sectordef_floor height speed :nil :nil (n2d (elem-get (elem-get sectors stair) +sectordef_floor)) :once)))
				(movers-stairs level sector (if (eql what :stairs8) 8 16)))
			(movers-hear movers :lift_start sector))
		((find what '(:light_most :light_least :light_full :light_dark))
			(elem-set s +sectordef_light (case what
				(:light_full +movers_light_full)
				(:light_dark +movers_light_dark)
				(:light_most (reduce (lambda (most r) (max most (elem-get r +sectordef_light))) round (elem-get s +sectordef_light)))
				(:light_least (reduce (lambda (least r) (min least (elem-get r +sectordef_light))) round (elem-get s +sectordef_light)))))
			(push (elem-get movers +mover_state_changed) sector))))

(defun movers-tag (movers level tag what speed)
	; (movers-tag movers level tag what speed)
	;the sectors of a tag set going, as a line of no front would
	(each (# (movers-start movers level %0 what speed :nil)) (movers-tagged (. level :find :sectors) tag)))

(defun movers-line (movers level line)
	; (movers-line movers level line) -> :t | :nil
	;what a line sets going set going, and a line of once made plain; one
	;that ends the level heard so, :exit or :secret; one used or shot heard
	;as :pressed, (line again), again if it may be again
	(defq lines (. level :find :lines) at (* line +linedef_size))
	(when (defq special (movers-special (elem-get lines (+ at +linedef_special))))
		(bind '(how what speed) special)
		(if (find how '(:use :use1)) (movers-hear movers :switch :nil))
		(if (find how '(:use :use1 :shoot :shoot1)) (movers-hear movers :pressed (list line (find how '(:use :shoot)))))
		(if (find what '(:exit :secret)) (movers-hear movers what :nil))
		(each (# (movers-start movers level %0 what speed line)) (movers-targets level line))
		(if (find how '(:use1 :walk1 :shoot1)) (elem-set lines (+ at +linedef_special) 0))
		:t))

(defun movers-cross? (ax ay bx by px py qx qy)
	; (movers-cross? ax ay bx by px py qx qy) -> :t | :nil
	;the step from p to q crosses the line from a to b
	(defq dx (- bx ax) dy (- by ay) ex (- qx px) ey (- qy py)
		s0 (- (* dx (- py ay)) (* dy (- px ax))) s1 (- (* dx (- qy ay)) (* dy (- qx ax)))
		t0 (- (* ex (- ay py)) (* ey (- ax px))) t1 (- (* ex (- by py)) (* ey (- bx px))))
	(and (< (* s0 s1) +double_0) (<= (* t0 t1) +double_0)))

(defun movers-along (lines corners at x y qx qy)
	; (movers-along lines corners at x y qx qy) -> :nil | double
	;how far along the way from x y to q the line at at is crossed, 0 to 1
	(defq v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2)))
		ax (elem-get corners v1) ay (elem-get corners (inc v1))
		bx (elem-get corners v2) by (elem-get corners (inc v2)))
	(when (movers-cross? ax ay bx by x y qx qy)
		(defq dx (- bx ax) dy (- by ay) ex (- qx x) ey (- qy y)
			d (- (* ex dy) (* ey dx)))
		(/ (- (* (- ax x) dy) (* (- ay y) dx)) d)))

(defun movers-use (movers level x y way_x way_y &optional specials colours)
	; (movers-use movers level x y way_x way_y [specials colours]) -> :t | :nil
	;the player at x y of the map uses what is in front of it, way a way of
	;length 1: the nearest line of a door or a switch it reaches; or with
	;specials, of those only, and none flagged secret, what one that moves
	;may open, as the game had it, (1) a plain door. A door of a key, or a
	;switch of one, opens only if its colour is of colours, the keys held,
	;else :locked is heard
	(bind '(lines corners) (gather level :lines :corners))
	(defq qx (+ x (* way_x +movers_reach)) qy (+ y (* way_y +movers_reach)) best :nil near +double_2)
	(each! (lambda ()
			(defq at (* (!) +linedef_size))
			(and (/= 0 (elem-get lines (+ at +linedef_special)))
				(defq special (movers-special (elem-get lines (+ at +linedef_special))))
				(if specials
					(and (find (elem-get lines (+ at +linedef_special)) specials) (not (bits? (elem-get lines (+ at +linedef_flags)) +lineflag_secret)))
					(find (elem-get special +special_how) '(:door :use :use1)))
				(defq along (movers-along lines corners at x y qx qy))
				(< along near) (setq near along best (!))))
		'() 0 (/ (length lines) +linedef_size))
	(cond
		((not best) :nil)
		((and (defq lock (pfind +movers_keys (elem-get lines (+ (* best +linedef_size) +linedef_special))))
				(not (find lock colours)))
			(movers-hear movers :locked :nil)
			:nil)
		((movers-line movers level best))))

(defun movers-shoot (movers level x y way_x way_y far)
	; (movers-shoot movers level x y way_x way_y far) -> :t | :nil
	;a shot from x y of the map its way, of length 1, no further than far:
	;a line of a shot it meets before any wall of one side set going
	(bind '(lines sides corners) (gather level :lines :sides :corners))
	(defq qx (+ x (* way_x far)) qy (+ y (* way_y far)) best :nil near +double_2 wall +double_2)
	(each! (lambda ()
			(defq at (* (!) +linedef_size) special (movers-special (elem-get lines (+ at +linedef_special))))
			(when (or (>= (elem-get lines (+ at +linedef_left)) (length sides)) (and special (find (elem-get special +special_how) '(:shoot :shoot1))))
				(when (defq along (movers-along lines corners at x y qx qy))
					(if (>= (elem-get lines (+ at +linedef_left)) (length sides)) (setq wall (min wall along)))
					(and special (find (elem-get special +special_how) '(:shoot :shoot1)) (< along near) (setq near along best (!))))))
		'() 0 (/ (length lines) +linedef_size))
	(and best (<= near wall) (movers-line movers level best)))

(defun movers-walk (movers level px py qx qy)
	; (movers-walk movers level px py qx qy) -> :nil | tag
	;the player's step from p to q of the map: each line of a walk it
	;crosses set going; one of a teleport crossed from its front, its
	;right, the tag of the sectors it sends the player to, (movers-tagged),
	;a line of once made plain
	(bind '(lines corners) (gather level :lines :corners))
	(defq to :nil)
	(each! (lambda ()
			(defq at (* (!) +linedef_size))
			(and (/= 0 (elem-get lines (+ at +linedef_special)))
				(defq special (movers-special (elem-get lines (+ at +linedef_special))))
				(find (elem-get special +special_how) '(:walk :walk1))
				(defq v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2)))
					ax (elem-get corners v1) ay (elem-get corners (inc v1))
					bx (elem-get corners v2) by (elem-get corners (inc v2)))
				(movers-cross? ax ay bx by px py qx qy)
				(cond
					((eql (elem-get special +special_what) :teleport)
						(when (< (- (* (- bx ax) (- py ay)) (* (- by ay) (- px ax))) +double_0)
							(setq to (elem-get lines (+ at +linedef_tag)))
							(if (eql (elem-get special +special_how) :walk1) (elem-set lines (+ at +linedef_special) 0))))
					((movers-line movers level (!))))))
		'() 0 (/ (length lines) +linedef_size))
	to)

(defun movers-far (ax ay bx by x y)
	; (movers-far ax ay bx by x y) -> double
	;how far a place is from the line from a to b, its nearest point
	(defq dx (- bx ax) dy (- by ay) ll (+ (* dx dx) (* dy dy))
		t (if (> ll +double_0) (max +double_0 (min +double_1 (/ (+ (* (- x ax) dx) (* (- y ay) dy)) ll))) +double_0)
		ex (- x (+ ax (* t dx))) ey (- y (+ ay (* t dy))))
	(sqrt (+ (* ex ex) (* ey ey))))

(defun movers-monster-walk (level px py qx qy reach)
	; (movers-monster-walk level px py qx qy reach) -> :nil | tag
	;a step from p to q of the map of one that moves: a teleport it may
	;take crossed from its front, or come to from its front, within reach
	;of it and nearer than it was, as a body that size meets the line
	;before its middle could cross it, the tag it sends it to, one of once
	;made plain; the player's teleports, and those of what moves only
	(bind '(lines corners) (gather level :lines :corners))
	(defq to :nil)
	(each! (lambda ()
			(defq at (* (!) +linedef_size) special (elem-get lines (+ at +linedef_special)))
			(and (not to) (find special +monster_teleports)
				(defq v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2)))
					ax (elem-get corners v1) ay (elem-get corners (inc v1))
					bx (elem-get corners v2) by (elem-get corners (inc v2)))
				(< (- (* (- bx ax) (- py ay)) (* (- by ay) (- px ax))) +double_0)
				(or (movers-cross? ax ay bx by px py qx qy)
					(and (< (defq dq (movers-far ax ay bx by qx qy)) reach) (< dq (movers-far ax ay bx by px py))))
				(setq to (elem-get lines (+ at +linedef_tag)))
				(find special +monster_teleports_once) (elem-set lines (+ at +linedef_special) 0)))
		'() 0 (/ (length lines) +linedef_size))
	to)

(defun movers-step (movers level dt under)
	; (movers-step movers level dt under) -> (sector ...)
	;each move on by a time: to its goal, then waiting there if it goes
	;back, then back, a platform's and a crusher's for ever; a door coming
	;down on the player, under it, the sector it is in or :nil, goes up
	;again, a crusher on it is heard :crush. The sectors moved, and those
	;whose light changed
	(defq sectors (. level :find :sectors) moved (elem-get movers +mover_state_changed) done (list)
		moves (elem-get movers +mover_state_moves))
	(elem-set movers +mover_state_changed (list))
	(. moves :each (lambda (key move)
		(bind '(part state goal speed wait back top pos kind sector after) move)
		(defq s (elem-get sectors sector) at (elem-get s part))
		(cond
			((eql state :waiting)
				(when (<= (setq wait (- wait dt)) +double_0)
					(movers-hear movers (cond ((or (= part +sectordef_floor) (eql kind :crush)) :lift_start)
						((> speed +movers_door_speed) :fast_shut) (:door_shut)) sector)
					(elem-set move +sector_move_state :going)
					(elem-set move +sector_move_goal back)
					(elem-set move +sector_move_back (if (find kind '(:perpetual :crush)) goal)))
				(elem-set move +sector_move_wait wait))
			((and (= part +sectordef_ceiling) (< goal at) under (= under sector) (< (- at (elem-get s +sectordef_floor)) +movers_room)
					(nql kind :crush))
				(movers-hear movers (if (> speed +movers_door_speed) :fast_open :door_open) sector)
				(elem-set move +sector_move_goal top)
				(elem-set move +sector_move_back (elem-get s +sectordef_floor)))
			(:t (and (eql kind :crush) under (= under sector) (< (- at (elem-get s +sectordef_floor)) +movers_room)
					(movers-hear movers :crush sector))
				(defq step (* speed dt) to (n2d goal)
					pos (if (< pos to) (min to (+ pos step)) (max to (- pos step)))
					now (if (= pos to) goal (n2i pos)))
				(elem-set move +sector_move_pos pos)
				(elem-set s part now)
				(push moved sector)
				(when (= now goal)
					(when after
						(elem-set s +sectordef_floor_flat (first after))
						(elem-set s +sectordef_special (second after)))
					(and (= part +sectordef_floor) (nql kind :perpetual) (movers-hear movers :lift_stop sector))
					(cond
						(back (elem-set move +sector_move_state :waiting)
							(elem-set move +sector_move_wait (case kind
								(:crush +double_0)
								(:perpetual +movers_lift_wait)
								(:t (cond
									;a door shut to open again, long; one open to shut
									((and (= part +sectordef_ceiling) (> back goal)) +movers_shut_wait)
									((= part +sectordef_ceiling) +movers_door_wait)
									(+movers_lift_wait))))))
						((push done key))))))))
	(each (# (. moves :erase %0)) done)
	moved)

;module
(export-symbols '(movers-sectors movers-make movers-use movers-walk movers-shoot movers-step movers-heard movers-stairs
	movers-monster-walk movers-tag))
(env-pop)
