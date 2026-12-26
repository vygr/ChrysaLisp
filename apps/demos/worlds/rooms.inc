;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the training rooms of Worlds: a stack made by hand, a room for each family
; of what there is in a level, for a player to learn it, and for a bot to be
; drilled in it with no app
;
; A room is one way that winds from its start to its hole, a lane to a row,
; and each lane has one thing to learn in it. The first two cells of a lane
; are bare, so there is a place to be put back to, (room-lane).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./solve.inc")

;how many lanes a room has and cells a lane, and how a thing of a lane goes:
;the way the lane does, or back along it
(defq +room_lanes 7 +room_on 0 +room_back 2
	;what is asked for in place of a grade, for one of these, the name of the
	;stack, which room has a black ball in it, and of what grade
	+room_grade 255 +room_foe 9 +room_foe_grade 3)

(env-push)

;the rooms: what each is called, what it is to learn, how many switches it has, 0 as many as are
;wanted, and its lanes, each a list of what is in it, by how far along it is:
;(:wall at bits) a wall after a cell, (:open at) none between a cell and the
;next lane, (:pad trick at world [way uses to
;there]) a thing, its way as the lane goes, and (:pair trick at world to) one
;at both ends
(defq *rooms* (list
	(list "Two worlds" "a wall in one world is not there in the other" 0
		(list)
		(list (list :wall 3 +side_light))
		(list (list :wall 3 +side_dark))
		(list (list :wall 2 +side_dark) (list :wall 4 +side_light))
		(list (list :pad +trick_trap 4 +side_light))
		(list (list :pad +trick_trap 3 +side_dark) (list :pad +trick_trap 5 +side_light))
		(list (list :wall 2 +side_light) (list :pad +trick_trap 4 +side_dark)))
	(list "Pits and speed" "take speed, and run at a pit" 0
		(list (list :pad +trick_speed 2 +side_both +room_on 1))
		(list (list :pad +trick_speed 2 +side_both +room_on 1) (list :pad +trick_gap 4 +side_both))
		(list (list :pad +trick_speed 2 +side_both +room_on 1) (list :pad +trick_gap 5 +side_both))
		(list (list :pad +trick_speed 2 +side_light +room_on 0) (list :pad +trick_gap 4 +side_both))
		(list (list :pad +trick_speed 2 +side_dark +room_on 1) (list :pad +trick_gap 4 +side_both))
		(list (list :pad +trick_speed 2 +side_both +room_on 1) (list :pad +trick_gap 4 +side_both))
		(list))
	(list "Keys" "each key opens the gate of its colour" 0
		(list (list :pad +trick_key 2 +side_both 0) (list :wall 4 (wall-gate 0)))
		(list (list :pad +trick_key 2 +side_dark 1) (list :wall 4 (wall-gate 1)))
		(list (list :pad +trick_key 2 +side_light 2) (list :wall 3 +side_light) (list :wall 4 (wall-gate 2)))
		(list) (list) (list) (list))
	(list "Slopes and ramps" "hold it up a slope, and climb a ramp at a run" 0
		(list (list :pad +trick_slope 3 +side_both 1) (list :pad +trick_slope 4 +side_both 1))
		(list (list :pad +trick_slope 2 +side_both 3) (list :pad +trick_slope 3 +side_both 3) (list :pad +trick_slope 4 +side_both 3))
		(list (list :pad +trick_chute 3 +side_both +room_on) (list :pad +trick_chute 4 +side_both +room_on))
		(list (list :pad +trick_chute 3 +side_light +room_back) (list :pad +trick_chute 4 +side_light +room_back))
		(list (list :pad +trick_chute 3 +side_both +room_back) (list :pad +trick_chute 4 +side_both +room_back))
		(list) (list))
	(list "Wind, glue and magnets" "some push, some hold, some let go in the other world" 0
		(list (list :pad +trick_wind 3 +side_both +room_on) (list :pad +trick_wind 4 +side_both +room_on))
		(list (list :pad +trick_wind 3 +side_light +room_back) (list :pad +trick_wind 4 +side_light +room_back))
		(list (list :pad +trick_wind 3 +side_both +room_on) (list :pad +trick_gap 4 +side_both))
		(list (list :pad +trick_glue 3 +side_both) (list :pad +trick_glue 4 +side_both))
		(list (list :pad +trick_magnet 3 +side_light))
		(list (list :pad +trick_magnet 3 +side_dark) (list :pad +trick_magnet 5 +side_light))
		(list))
	(list "Senders" "they put you somewhere else" 0
		(list (list :pair +trick_jump 2 +side_light 5) (list :wall 3 +side_both))
		(list (list :pad +trick_jump 3 +side_light +room_on 0 3 +side_dark) (list :wall 3 +side_light))
		(list (list :pair +trick_tunnel 2 +side_light 5) (list :wall 3 +side_both))
		(list (list :pair +trick_bridge 2 +side_light 5) (list :wall 2 +side_both) (list :wall 4 +side_both))
		(list (list :pad +trick_spring 2 +side_light +room_on 0 4) (list :wall 2 +side_both))
		(list (list :pad +trick_flipper 2 +side_both +room_on 0 5))
		(list))
	(list "Crushers, lasers and furnaces" "wait for it, then do not stop" 0
		(list (list :pad +trick_crusher 3 +side_both +room_on))
		(list (list :pad +trick_crusher 3 +side_both +room_on) (list :pad +trick_crusher 5 +side_both +room_on))
		(list (list :pad +trick_laser 3 +side_both +room_on))
		(list (list :pad +trick_laser 3 +side_both +room_on) (list :pad +trick_crusher 5 +side_both +room_on))
		(list (list :pad +trick_furnace 3 +side_both +room_on 2) (list :pad +trick_furnace 4 +side_both +room_on 2))
		(list (list :pad +trick_furnace 2 +side_both +room_on 4) (list :pad +trick_furnace 3 +side_both +room_on 4) (list :pad +trick_furnace 4 +side_both +room_on 4) (list :pad +trick_furnace 5 +side_both +room_on 4))
		(list))
	(list "Weight" "heavy breaks a cracked wall, light goes over a trapdoor" 0
		(list (list :pad +trick_heavy 2 +side_both +room_on 0) (list :wall 4 (bit-mask +side_both +side_weak)))
		(list (list :pad +trick_light 3 +side_both +room_on 0))
		(list (list :pad +trick_light 2 +side_both +room_on 0) (list :pad +trick_trapdoor 4 +side_both))
		(list (list :pad +trick_heavy 3 +side_both +room_on 0))
		(list (list :pad +trick_heavy 2 +side_both +room_on 1) (list :wall 4 (bit-mask +side_both +side_weak)))
		(list (list :pad +trick_light 2 +side_both +room_on 1))
		(list (list :pad +trick_light 2 +side_both +room_on 1) (list :pad +trick_trapdoor 4 +side_both)))
	(list "Counted switches" "only so many switches, and a plus is more" 2
		(list (list :wall 3 +side_light))
		(list (list :wall 3 +side_dark))
		(list (list :pad +trick_fill 3 +side_both))
		(list (list :wall 2 +side_light) (list :wall 4 +side_dark))
		(list (list :pad +trick_fill 3 +side_both))
		(list (list :pad +trick_drain 3 +side_light) (list :wall 1 +side_dark))
		(list))
	(list "The black ball" "it pushes, and so can you" 0
		;halls of two lanes, with room to go round it: the first with
		;nothing to be pushed into, then a pit, then a pit and a trap
		(list (list :open 2) (list :open 3) (list :open 4))
		(list)
		(list (list :open 2) (list :open 3) (list :open 4))
		(list (list :pad +trick_gap 3 +side_both) (list :wall 5 +side_light))
		(list (list :open 2) (list :open 3) (list :open 4) (list :pad +trick_trap 5 +side_light))
		(list (list :pad +trick_gap 3 +side_both) (list :wall 5 +side_dark))
		(list (list :wall 3 +side_light)))))

(defun room-cell (lane at)
	; (room-cell lane at) -> cell
	;so far along a lane: they go east and west by turns, each from under the
	;end of the last
	(+ (* lane +room_lanes) (if (= (logand lane 1) 0) at (- (dec +room_lanes) at))))

(defun room-lane (cell)
	; (room-lane cell) -> (lane at)
	(defq lane (/ cell +room_lanes) x (% cell +room_lanes))
	(list lane (if (= (logand lane 1) 0) x (- (dec +room_lanes) x))))

(defun room-board (index)
	; (room-board index) -> board
	(defq w +room_lanes cells (* w w) walls (fill (cap (* cells +ways) (nums)) (* cells +ways) 0) items (list))
	(times cells
		(defq cell (!) x (% cell w) y (/ cell w))
		(each (lambda ((edge way)) (if edge (elem-set walls (+ (* cell +ways) way) +side_both)))
			(list (list (= y 0) +go_north) (list (= x (dec w)) +go_east) (list (= y (dec w)) +go_south) (list (= x 0) +go_west)))
		;a lane has a wall to the next, but at its end
		(and (< y (dec w)) (/= (second (room-lane cell)) (dec w)) (wall-set walls w cell +go_south +side_both)))
	(bind '(& & flips &rest lanes) (elem-get *rooms* index))
	(each (lambda (things)
			(defq lane (!) on (if (= (logand lane 1) 0) +go_east +go_west) turned (# (logand (+ on %0) (const (dec +ways)))))
			(each (lambda ((kind &rest what))
					(case kind
						(:wall (wall-set walls w (room-cell lane (first what)) on (second what)))
						(:open (wall-set walls w (room-cell lane (first what)) +go_south 0))
						(:pad (bind '(trick at world &optional way uses to there) what)
							(push items (board-item trick (room-cell lane at) world
								;which gate a key is of is no way
								(if (= trick +trick_key) way (turned (ifn way +room_on)))
								uses (if to (room-cell lane to)) there)))
						(:pair (bind '(trick at world to) what)
							(push items (board-item trick (room-cell lane at) world (turned +room_on) 0 (room-cell lane to))
								(board-item trick (room-cell lane to) world (turned +room_back) 0 (room-cell lane at))))))
				things))
		lanes)
	;its hole is open in the world that is the shortest way to
	(defq light (list w w 0 (dec cells) walls items flips +side_light +side_light) dark (elem-set (cat light) +board_exit_in +side_dark)
		long (# (if (defq route (first (board-solve %0 (board-start %0)))) (length route) +max_int)))
	(if (<= (long light) (long dark)) light dark))

(defun room-made (index)
	; (room-made index) -> made
	;a room as a level of a stack is made, (board-level)
	(defq board (room-board index))
	(list board (board-solve board (board-start board)) 0))

(defun room-foe-grade (index)
	; (room-foe-grade index) -> grade
	;what the black ball of a room is of, 0 for none
	(if (= index +room_foe) +room_foe_grade 0))

;module
(export-symbols '(*rooms* room-cell room-lane room-board room-made room-foe-grade))
(env-pop)
