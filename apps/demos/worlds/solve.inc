;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the way through a level of Worlds, ./board.inc, from any state of play, the
; shortest there is: every state the ball can be in from that one is found,
; so if none of them is in the hole there is no way through
;
; The one solver has two uses. As a level is made it is asked of the start,
; that it can be done; and as it is played, of the state of play, that it
; still can be: the try is lost, there and then, once it can not.
;
; A state is the cell the ball is on, the world the player is in, the uses
; left of each power, the switches left, and the way it is going if a gap
; is next that way, as a gap is taken only at a run, and the gates open.
; Nothing else is needed,
; as what is taken is there to be taken again. A step rolls to the next
; cell, leaps a gap, or switches worlds; and a use may be wasted anywhere,
; which no way through needs, but leaves a state that must have one too.
;
; The ways into what ends a try are left out, so the way found never needs
; an enemy timed, and is there however they move. But a player may dodge
; one, so a try in play is lost only if there is no way with the enemies
; gone by, +seek_dodge, either.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./board.inc")

;a level solved: the steps of the shortest way, each a +go, :nil if there
;is none; how many states were found, and of those how many have no way to
;the hole, stuck, 0 if not asked for; and how many of its steps go against
;a wind
(enums +solved 0
	(enum route states stuck against))
;how it is solved: all its states found, and those stuck counted, not only
;those as near as the hole; with no switch of worlds by the player; with
;an enemy gone by; with what is under the ball had already, or not to be
;had; and with no step against a wind
(bits +seek 0
	(bit all alone dodge had with))

;module
(env-push)

;the worlds there are, and how many ways a ball goes, +go_flip for none
(defq +solve_worlds 2 +solve_ways +go_size
	;how many steps longer a way with no wind against it may be
	+solve_round 12)

(defun solve-blown (cell way world)
	; (solve-blown cell way world) -> :t | :nil
	;is there a wind on a cell, in that world, against going that way
	(and (defq item (elem-get on cell)) (= (first item) +trick_wind) (= (elem-get item +item_world) world)
		(= (elem-get item +item_way) (way-back way))))

(defun solve-against (play way)
	; (solve-against play way) -> :t | :nil
	;does a step that way go against a wind, on to a cell with one, or off it
	;any way but that it blows
	(or (and (defq item (elem-get on (first play))) (= (first item) +trick_wind) (= (elem-get item +item_world) (second play)) (/= (elem-get item +item_way) way))
		(solve-blown (cell-by w way (first play)) way (second play))))

(defun solve-gap (cell)
	; (solve-gap cell) -> :t | :nil
	(and (defq item (elem-get on cell)) (= (first item) +trick_gap)))

(defun solve-state (play way)
	; (solve-state play way) -> num
	;the number of a state, the way it goes kept only if a gap is next
	(defq cell (first play) n (+ (* cell +solve_worlds) (if (= (second play) +side_dark) 1 0)))
	(and (/= way +go_flip) (or (wall-stops? walls cell way (second play) (elem-get play +play_open)) (not (solve-gap (cell-by w way cell))))
		(setq way +go_flip))
	(each! (# (setq n (+ (* n held) %0))) (list play) +play_power +play_flips)
	(+ (* (+ (* (+ (* n +solve_ways) way) most) (elem-get play +play_flips)) opens) (elem-get play +play_open)))

(defun solve-play (state)
	; (solve-play state) -> (play way)
	;the state of play of a number, and the way the ball goes
	(defq play (cap +play_size (nums)) open (% state opens) state (/ state opens) flips (% state most) n (/ state most) way (% n +solve_ways) n (/ n +solve_ways) powers (nums))
	(times (const (- +play_flips +play_power)) (push powers (% n held)) (setq n (/ n held)))
	(push play (/ n +solve_worlds) (if (= (% n +solve_worlds) 0) +side_light +side_dark))
	(reach (# (push play %0)) powers)
	(list (push play flips open) way))

(defun solve-arrive (play way)
	; (solve-arrive play way) -> :nil | num
	;the state of the ball come to a cell, or to its world, :nil a try ended
	(defq said (play-come board on play))
	(unless (eql said +said_lost)
		(solve-state play (if (eql said +said_jumped) +go_flip way))))

(defun solve-switched (play way)
	; (solve-switched play way) -> :nil | num
	;as (solve-arrive), of a ball there already as its world came, or as it
	;is asked of: not ended by what is under it
	(if (play-spared? on play) (solve-state play way) (solve-arrive play way)))

(defun solve-spend (play i)
	; (solve-spend play i) -> play
	;another with a use of a power gone, the one a state has there
	(elem-set (cat play) i (dec (elem-get play i))))

(defun solve-to-cell (play cell way)
	; (solve-to-cell play cell way) -> :nil | num
	;the state of the ball gone on to a cell that way
	(unless (solve-gap cell)
		;come to against a wind, or in glue, it has no run
		(solve-arrive (elem-set (cat play) +play_cell cell) (if (or (solve-blown cell way (second play)) (play-glued? on cell (second play))) +go_flip way))))

(defun solve-roll (play going way)
	; (solve-roll play going way) -> :nil | num
	;the state after a step that way, going the way it was, :nil if it can't
	(defq cell (first play) open (elem-get play +play_open) stops (wall-stops? walls cell way (second play) open) weak (and stops (bits? (wall-at walls cell way) +side_weak)))
	(unless (or (play-held? on cell (second play)) (and stops (nand weak (> (elem-get play (play-power +trick_heavy)) 0))) (and (bits? seek +seek_with) (solve-against play way)))
		(if weak (setq play (solve-spend play (play-power +trick_heavy))))
		(defq to (cell-by w way cell))
		(cond
			((not (solve-gap to)) (solve-to-cell play to way))
			((wall-stops? walls to way (second play) open) :nil)
			;over a gap, thrown, or at a run with no wind against it nor glue
			;under it, to the cell past it
			((eql way (play-throws? w on cell (second play))) (solve-to-cell play (cell-by w way to) way))
			((and (= going way) (not (solve-blown cell way (second play))) (not (play-glued? on cell (second play))) (> (elem-get play (play-power +trick_speed)) 0))
				(solve-to-cell (solve-spend play (play-power +trick_speed)) (cell-by w way to) way)))))

(defun solve-flip (play going)
	; (solve-flip play going) -> :nil | num
	;the state after a switch, :nil if there is none left or it ends a try
	(defq flips (elem-get play +play_flips))
	(when (or (= most 1) (> flips 0))
		(setq play (elem-set (cat play) +play_flips (max 0 (dec flips))))
		(solve-switched (elem-set play +play_world (logxor (second play) +side_both)) going)))

(defun solve-to (next step)
	; (solve-to next step)
	;a step from this state to the next, come to first by it or not. One
	;come to already with as many switches left or more, and all else the
	;same, was as near to the hole by that, so it is not gone on from, but
	;where those stuck are to be counted
	(when (bits? seek +seek_all)
		(push froms state)
		(push tos next))
	(when (and (= (elem-get came next) -1)
			(or (bits? seek +seek_all)
				(progn (defq left (% (/ next opens) most) but (+ (* (/ next (* most opens)) opens) (% next opens)))
					(if (> left (elem-get lefts but)) (elem-set lefts but left)))))
		(elem-set came next state)
		(elem-set by next step)
		(push order next)))

(defun solve-route (state)
	; (solve-route state) -> (step ...)
	;the steps that came to a state from the first, those against a wind
	;counted
	(defq out (list))
	(while (/= (defq before (elem-get came state)) state)
		(push out (defq step (elem-get by state)))
		(and (<= 0 step (const (dec +ways))) (solve-against (first (solve-play before)) step) (++ against))
		(setq state before))
	(reverse out))

(defun solve-back ()
	; (solve-back) -> num
	;how many states have a way to the hole, found back from those in it:
	;the steps into each state are a chain, its last step, and before each
	;the one before
	(defq heads (fill (cap all (nums)) all -1) links (cap (length tos) (nums)) seen (fill (cap all (nums)) all 0) out (cat ends) j 0)
	(each (lambda (to)
			(push links (elem-get heads to))
			(elem-set heads to (!)))
		tos)
	(each (# (elem-set seen %0 1)) ends)
	(while (< j (length out))
		(defq link (elem-get heads (elem-get out j)))
		(while (/= link -1)
			(defq from (elem-get froms link))
			(when (= (elem-get seen from) 0)
				(elem-set seen from 1)
				(push out from))
			(setq link (elem-get links link)))
		(++ j))
	(length out))

(defun board-solve (board play &optional seek)
	; (board-solve board play [seek]) -> solved
	;the shortest way through a level from a state of play, a +play, as a
	;+solved; seek its +seek bits, none if not given
	(enum-bind +board board w h start hole walls items)
	(setd seek 0)
	(defq cells (* w h) on (board-on board)
		;one more than the most switches there can be, and uses of a power
		most (inc (elem-get board +board_flips)) held 1
		;how many ways the gates may be, each open or not
		opens (<< 1 (reduce (# (if (= (first %1) +trick_key) (max %0 (inc (elem-get %1 +item_way))) %0)) items 0)))
	(if (bits? seek +seek_dodge)
		(setq on (map (# (and %0 (/= (first %0) +trick_enemy) %0)) on)))
	(each! (# (setq held (max held (inc %0)))) (list play) +play_power +play_flips)
	(each (# (setq held (max held (inc (elem-get %0 +item_uses))))) items)
	(defq ;how many states there may be, and of each the one it was first
		;come to from, and by which step, -1 not come to
		all (reduce! (lambda (n &ignore) (* n held)) (list play) (* cells +solve_worlds +solve_ways most opens) +play_power +play_flips)
		came (fill (cap all (nums)) all -1) by (fill (cap all (nums)) all -1)
		;of each but for its switches, the most it was come to with
		lefts (if (bits? seek +seek_all) '() (fill (cap (/ all most) (nums)) (/ all most) -1))
		;the states in the order come to, each step from one to another, and
		;those that end in the hole
		order (nums) froms (nums) tos (nums) ends (nums) against 0
		state (if (bits? seek +seek_had) (solve-state play +go_flip) (solve-switched (cat (nums) play) +go_flip)) i 0)
	(when state
		(push order state)
		(elem-set came state state))
	(while (< i (length order))
		(setq state (elem-get order i))
		(bind '(play going) (solve-play state))
		;the other tasks of the node have a turn
		(if (= (% (++ i) 64) 0) (task-slice))
		(cond
			((= (first play) hole)
				(push ends state)
				;the first come to is the nearest
				(unless (bits? seek +seek_all) (setq i (length order))))
			(:t (each! (lambda ()
						(if (defq next (solve-roll play going (!))) (solve-to next (!))))
					'() 0 +ways)
				(unless (bits? seek +seek_alone)
					(if (defq next (solve-flip play going)) (solve-to next +go_flip)))
				;stopped, or a use wasted, no step of a way through: with less to
				;use the hole is never nearer, so only those stuck are found by it
				(when (bits? seek +seek_all)
					(if (/= going +go_flip) (solve-to (solve-state play +go_flip) -1))
					(each! (lambda (left)
							(if (> left 0) (solve-to (solve-state (solve-spend play (!)) going) -1)))
						(list play) +play_power +play_flips)))))
	(list (if (nempty? ends) (solve-route (first ends))) (length order)
		(if (bits? seek +seek_all) (- (length order) (solve-back)) 0) against))

(defun solve-left (board play seek)
	; (solve-left board play seek) -> :nil | (step ...)
	;the shortest way, or if that goes against a wind one that goes against
	;none, where there is one not much longer
	(bind '(route & & against) (board-solve board play seek))
	(if (and route (> against 0) (defq calm (first (board-solve board play (+ seek +seek_with)))) (<= (length calm) (+ (length route) +solve_round)))
		calm route))

(defun board-left (board play &optional had seek)
	; (board-left board play [had seek]) -> :nil | (step ...)
	;a way left from a state of play, had if what is under the ball has been
	;had. If not, it may be had yet, and the way begins with that,
	;+go_here, or gone by at the side of its cell
	(setd seek 0)
	(ifn (unless had
			(when (defq item (play-item (board-on board) play) route (solve-left board play seek))
				(if (or (not item) (= (first item) +trick_wind) (= (first item) +trick_glue) (= (first item) +trick_magnet) (= (first item) +trick_gap) (<= +trick_crusher (first item) +trick_furnace) (item-ends? item)) route
					(cat (list +go_here) route))))
		(solve-left board play (+ seek +seek_had))))

(defun board-lost? (board play &optional had)
	; (board-lost? board play [had]) -> :t | :nil
	;is there no way left to the hole from a state of play, (board-left), an
	;enemy gone by or not
	(not (board-left board play had +seek_dodge)))

;module
(export-symbols '(board-solve board-left board-lost?))
(env-pop)
