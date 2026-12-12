;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What moves in a level: the ceilings of doors and the floors of lifts, a
; sector each, set going by a line: used, a door's own, or a switch of a
; tag's, or walked over, of a tag's. A line's special number says which,
; as the map's format has them: what sets it going, the line used or
; crossed, once or every time; what moves, a door open and shut after a
; while, open, shut, or a lift down and back up after a while; and how fast.
; A door of a key opens only for the player holding a key of its colour.
;
; A door opens to 4 under the lowest ceiling round it, and shuts to its
; floor, opening again if the player is under it. A lift goes down to the
; lowest floor round it. A sector's floor and ceiling are its own in the
; level, set as they move, so what is drawn and what is walked on are of
; the one height, bake.inc and walk.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")

;module
(env-push)

;the specials: (number how what speed), how :door its own door used,
;:use a switch, :use1 once, :walk crossed, :walk1 once; what :open_shut
;:open :shut :lift; speed of the map's units a tic
(defq +movers_specials ''(
	(1 :door :open_shut 2) (26 :door :open_shut 2) (27 :door :open_shut 2) (28 :door :open_shut 2)
	(31 :door :open 2) (32 :door :open 2) (33 :door :open 2) (34 :door :open 2)
	(117 :door :open_shut 8) (118 :door :open 8)
	(29 :use1 :open_shut 2) (50 :use1 :shut 2) (103 :use1 :open 2) (111 :use1 :open_shut 8)
	(112 :use1 :open 8) (113 :use1 :shut 8)
	(61 :use :open 2) (63 :use :open_shut 2) (42 :use :shut 2) (114 :use :open_shut 8)
	(115 :use :open 8) (116 :use :shut 8)
	(2 :walk1 :open 2) (3 :walk1 :shut 2) (4 :walk1 :open_shut 2) (108 :walk1 :open_shut 8)
	(109 :walk1 :open 8) (110 :walk1 :shut 8)
	(86 :walk :open 2) (90 :walk :open_shut 2) (75 :walk :shut 2) (105 :walk :open_shut 8)
	(106 :walk :open 8) (107 :walk :shut 8)
	(10 :walk1 :lift 4) (88 :walk :lift 4) (21 :use1 :lift 4) (62 :use :lift 4)
	(39 :walk1 :teleport 0) (97 :walk :teleport 0)
	(121 :walk1 :lift 8) (120 :walk :lift 8) (122 :use1 :lift 8) (123 :use :lift 8)))

;the speed of a door that is not fast, the tics of a second, how long a
;door stays open and a lift down, how far
;under the ceiling round it a door opens, how far a use reaches, and the
;least room under a door the player fits in
(defq +movers_door_speed (n2d 70) +movers_tics (n2d 35) +movers_door_wait (n2d 4.3) +movers_lift_wait +double_3
	+movers_door_gap 4 +movers_reach (n2d 64) +movers_room 56
	;a line's flag that it is secret, shown as a wall, never opened by one that moves
	+movers_secret 32
	;the doors of a key, by their specials, and its colour
	+movers_keys ''((26 :blue) (27 :yellow) (28 :red) (32 :blue) (33 :red) (34 :yellow)))

(defun movers-special (special)
	; (movers-special special) -> :nil | (how what speed)
	(some (# (if (= (first %0) special) (rest %0))) +movers_specials))

(defun movers-tagged (sectors tag)
	; (movers-tagged sectors tag) -> (sector ...)
	(defq out (list))
	(each (lambda (sector) (if (= (last sector) tag) (push out (!)))) sectors)
	out)

(defun movers-targets (level line)
	; (movers-targets level line) -> (sector ...)
	;the sectors a line sets going: a door's own, behind it, else those of
	;its tag
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq at (* line 7) left (elem-get lines (+ at 6)))
	(cond
		((not (defq special (movers-special (elem-get lines (+ at 3))))) '())
		((eql (first special) :door)
			(if (< left (length sides)) (list (last (elem-get sides left))) '()))
		((= (defq tag (elem-get lines (+ at 4))) 0) '())
		((movers-tagged sectors tag))))

(defun movers-sectors (level)
	; (movers-sectors level) -> nums
	;of each sector, 1 if any line may set it going, else 0
	(bind '(lines sectors) (gather level :lines :sectors))
	(defq out (fill (nums) (length sectors) 0))
	(each! (lambda ()
			(each (# (elem-set out %0 1)) (movers-targets level (!))))
		'() 0 (/ (length lines) 7))
	out)

(defun movers-round (level sector)
	; (movers-round level sector) -> (sector ...)
	;the sectors next to one, across its lines of two sides
	(bind '(lines sides) (gather level :lines :sides))
	(defq out (list))
	(each! (lambda ()
			(defq at (* (!) 7) right (elem-get lines (+ at 5)) left (elem-get lines (+ at 6)))
			(when (and (< right (length sides)) (< left (length sides)))
				(defq a (last (elem-get sides right)) b (last (elem-get sides left)))
				(cond
					((= a sector) (push out b))
					((= b sector) (push out a)))))
		'() 0 (/ (length lines) 7))
	out)

(defun movers-make ()
	; (movers-make) -> movers
	;nothing moving yet, nothing heard: (moves heard), heard a list of
	;what was done to be heard, (what sector), what :door_open :door_shut
	;:fast_open :fast_shut :lift_start :lift_stop :switch, the sector :nil
	;for a switch, where the player is; moves an Fmap of a sector to its move, (part state
	;goal speed wait back top at): part 0 its floor, 1 its ceiling; state
	;:going to goal, or :waiting for so long before going back, if back
	;is a height; top the height a door opens to; at where it is, a double,
	;the sector's height the whole number of it
	(list (Fmap 31) (list)))

(defun movers-heard (movers)
	; (movers-heard movers) -> ((what sector) ...)
	;what was done since last asked
	(defq heard (second movers))
	(elem-set movers 1 (list))
	heard)

(defun movers-hear (movers what sector)
	; (movers-hear movers what sector)
	(push (second movers) (list what sector)))

(defun movers-start (movers level sector what speed)
	; (movers-start movers level sector what speed)
	;a sector set going, unless it is already
	(unless (. (first movers) :find sector)
		(defq sectors (. level :find :sectors) round (map (# (elem-get sectors %0)) (movers-round level sector))
			speed (* (n2d speed) +movers_tics) fast (> speed +movers_door_speed))
		(bind '(floor ceiling &ignore) (elem-get sectors sector))
		(defq top (- (reduce (lambda (most s) (min most (second s))) round 32767) +movers_door_gap)
			low (reduce (lambda (least s) (min least (first s))) round floor))
		(defq moves (first movers))
		(case what
			((:open :open_shut)
				(when (> top ceiling)
					(. moves :insert sector (list 1 :going top speed +double_0 (if (eql what :open_shut) floor) top (n2d ceiling)))
					(movers-hear movers (if fast :fast_open :door_open) sector)))
			(:shut
				(when (> ceiling floor)
					(. moves :insert sector (list 1 :going floor speed +double_0 :nil top (n2d ceiling)))
					(movers-hear movers (if fast :fast_shut :door_shut) sector)))
			(:lift
				(when (< low floor)
					(. moves :insert sector (list 0 :going low speed +double_0 floor :nil (n2d floor)))
					(movers-hear movers :lift_start sector))))))

(defun movers-line (movers level line)
	; (movers-line movers level line) -> :t | :nil
	;what a line sets going set going, and a line of once made plain
	(defq lines (. level :find :lines) at (* line 7))
	(when (defq special (movers-special (elem-get lines (+ at 3))))
		(bind '(how what speed) special)
		(if (find how '(:use :use1)) (movers-hear movers :switch :nil))
		(each (# (movers-start movers level %0 what speed)) (movers-targets level line))
		(if (find how '(:use1 :walk1)) (elem-set lines (+ at 3) 0))
		:t))

(defun movers-cross? (ax ay bx by px py qx qy)
	; (movers-cross? ax ay bx by px py qx qy) -> :t | :nil
	;the step from p to q crosses the line from a to b
	(defq dx (- bx ax) dy (- by ay) ex (- qx px) ey (- qy py)
		s0 (- (* dx (- py ay)) (* dy (- px ax))) s1 (- (* dx (- qy ay)) (* dy (- qx ax)))
		t0 (- (* ex (- ay py)) (* ey (- ax px))) t1 (- (* ex (- by py)) (* ey (- bx px))))
	(and (< (* s0 s1) +double_0) (<= (* t0 t1) +double_0)))

(defun movers-use (movers level x y way_x way_y &optional specials colours)
	; (movers-use movers level x y way_x way_y [specials colours]) -> :t | :nil
	;the player at x y of the map uses what is in front of it, way a way of
	;length 1: the nearest line of a door or a switch it reaches; or with
	;specials, of those only, and none flagged secret, what one that moves
	;may open, as the game had it, (1) a plain door. A door of a key opens
	;only if its colour is of colours, the keys held, else :locked is heard
	(bind '(lines corners) (gather level :lines :corners))
	(defq qx (+ x (* way_x +movers_reach)) qy (+ y (* way_y +movers_reach)) best :nil near +double_2)
	(each! (lambda ()
			(defq at (* (!) 7))
			(when (and (/= 0 (elem-get lines (+ at 3)))
					(defq special (movers-special (elem-get lines (+ at 3))))
					(if specials
						(and (find (elem-get lines (+ at 3)) specials) (= 0 (logand (elem-get lines (+ at 2)) +movers_secret)))
						(find (first special) '(:door :use :use1))))
				(defq v1 (* 2 (elem-get lines at)) v2 (* 2 (elem-get lines (inc at)))
					ax (elem-get corners v1) ay (elem-get corners (inc v1))
					bx (elem-get corners v2) by (elem-get corners (inc v2)))
				(when (movers-cross? ax ay bx by x y qx qy)
					;how far along the reach it is met
					(defq dx (- bx ax) dy (- by ay) ex (- qx x) ey (- qy y)
						d (- (* ex dy) (* ey dx)) along (/ (- (* (- ax x) dy) (* (- ay y) dx)) d))
					(when (< along near) (setq near along best (!))))))
		'() 0 (/ (length lines) 7))
	(cond
		((not best) :nil)
		((and (defq lock (some (# (if (= (first %0) (elem-get lines (+ (* best 7) 3))) (second %0))) +movers_keys))
				(not (find lock colours)))
			(movers-hear movers :locked :nil)
			:nil)
		((movers-line movers level best))))

(defun movers-walk (movers level px py qx qy)
	; (movers-walk movers level px py qx qy) -> :nil | tag
	;the player's step from p to q of the map: each line of a walk it
	;crosses set going; one of a teleport crossed from its front, its
	;right, the tag of the sectors it sends the player to, (movers-tagged),
	;a line of once made plain
	(bind '(lines corners) (gather level :lines :corners))
	(defq to :nil)
	(each! (lambda ()
			(defq at (* (!) 7))
			(and (/= 0 (elem-get lines (+ at 3)))
				(defq special (movers-special (elem-get lines (+ at 3))))
				(find (first special) '(:walk :walk1))
				(defq v1 (* 2 (elem-get lines at)) v2 (* 2 (elem-get lines (inc at)))
					ax (elem-get corners v1) ay (elem-get corners (inc v1))
					bx (elem-get corners v2) by (elem-get corners (inc v2)))
				(movers-cross? ax ay bx by px py qx qy)
				(cond
					((eql (second special) :teleport)
						(when (< (- (* (- bx ax) (- py ay)) (* (- by ay) (- px ax))) +double_0)
							(setq to (elem-get lines (+ at 4)))
							(if (eql (first special) :walk1) (elem-set lines (+ at 3) 0))))
					((movers-line movers level (!))))))
		'() 0 (/ (length lines) 7))
	to)

(defun movers-step (movers level dt under)
	; (movers-step movers level dt under) -> (sector ...)
	;each move on by a time: to its goal, then waiting there if it goes
	;back, then back; a door coming down on the player, under it, the
	;sector it is in or :nil, goes up again. The sectors moved
	(defq sectors (. level :find :sectors) moved (list) done (list) moves (first movers))
	(. moves :each (lambda (sector move)
		(bind '(part state goal speed wait back top pos) move)
		(defq s (elem-get sectors sector) at (elem-get s part))
		(cond
			((eql state :waiting)
				(when (<= (setq wait (- wait dt)) +double_0)
					(movers-hear movers (cond ((= part 0) :lift_start) ((> speed +movers_door_speed) :fast_shut) (:door_shut)) sector)
					(elem-set move 1 :going)
					(elem-set move 2 back)
					(elem-set move 5 :nil))
				(elem-set move 4 wait))
			((and (= part 1) (< goal at) under (= under sector) (< (- at (first s)) +movers_room))
				(movers-hear movers (if (> speed +movers_door_speed) :fast_open :door_open) sector)
				(elem-set move 2 top)
				(elem-set move 5 (first s)))
			(:t (defq step (* speed dt) to (n2d goal)
					pos (if (< pos to) (min to (+ pos step)) (max to (- pos step)))
					now (if (= pos to) goal (n2i pos)))
				(elem-set move 7 pos)
				(elem-set s part now)
				(push moved sector)
				(when (= now goal)
					(if (= part 0) (movers-hear movers :lift_stop sector))
					(cond
						(back (elem-set move 1 :waiting)
							(elem-set move 4 (if (= part 1) +movers_door_wait +movers_lift_wait)))
						((push done sector))))))))
	(each (# (. moves :erase %0)) done)
	moved)

;module
(export-symbols '(movers-sectors movers-make movers-use movers-walk movers-step movers-heard))
(env-pop)
