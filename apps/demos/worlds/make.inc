;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the levels of a stack of Worlds, ./board.inc, made of the stack's name,
; the same for anyone given it, each proved to have a way through by
; ./solve.inc before it is given
;
; Where each level of a stack starts, its hole, and the world it is begun in
; are known of the name before any is made, (stack-plan), so all may be made
; at once, each by another task.
;
; The way through is laid first, from the start to the hole, as long as it is
; to be and over as much of the board, (make-path), and then a maze is grown
; round it, with one way between any two cells, (make-grown): to make mazes
; till one had such a way between those two took most of the time there was.
; Locks are put along the way, a gap or a weak wall,
; each with its power somewhere before it, or a wall that only a jump
; somewhere before it goes past, or a gate, its key somewhere before it, on a
; big board far off; then what is in one world only,
; so that the way through must go from one to the other: what ends a try
; now in the light and now in the dark, and a wind against the run at a gap
; in the world its power is taken in. There are pits off the way as well, by
; it, with nothing past them that is wanted, (make-pits).
;
; That maze is one world's. The other's is another, of the same cells
; between the same locks, (make-other), and what keeps a lock from being
; gone round, the walls between what is before it and after, is of steel,
; in both. Then the way through each world is cut by walls of its own.
;
; That is only a likely level. One will do if it has a way through, if it
; can not be done in one world, and, but for the last of a stack, if there
; is nowhere in it to be stuck. Many have none, both worlds shut at the one
; place, which is seen by the walls alone, (board-open?), long before the
; solver would be sure of it. Of the first few that will do, the one
; whose shortest way switches worlds the most, and of those the longest, is
; the level. The hole may be next to the start, and now and then is put
; there, but none will do whose way to it is short, (make-least), or goes
; over too little of the board, (route-cover). As two mazes laid over each
; other are full of short ways by a switch, the maze is made rooms along the
; way through, each walled round in both worlds but for a door to the next.
;
; A tunnel is a stretch of the way through that runs straight and then turns
; off, (make-tunnels): steel down both its sides and across its end, gone
; into in the one world and left, by a door in its side, only in the other.
; Some have a row of magnets in them, one in the one world and the next in
; the other, each to be got out of by a switch that has the next take hold.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")
(import "./solve.inc")

;how a level of a stack is: how many cells across and down, the locks on
;the way, how many more of them are gates, how many of what ends a try are on it, how many jumps are,
;and with none no lock is one, the walls taken out, how many cut each
;world, 0 if the two are to be the same, the most uses of a power, the
;switches it has, 0 as many as wanted, the most steps its way through may
;be, how many of the nine parts of the board it is to go over at the least,
;(route-cover), how many tunnels, if so many fit, how many cells of glue,
;how many tunnels under the floor, how many bridges, how many pits off the
;way through, how many magnets, how
;many of its tunnels have a row of them, how many springs, how
;many flippers, how many crushers, how many lasers, how many furnaces, how many slopes, how many chutes, and may the ball be
;stuck in it
(enums +plan 0
	(enum span locks gates deadlies jumps opened cuts uses flips way cover tunnels glues tubes bridges pits magnets rows springs flippers crushers lasers furnaces slopes chutes stuck))
;a level made: it, solved, a +solved, and how many times its shortest way
;switches worlds
(enums +made 0
	(enum board solved switched))

(defq ;the stacks there are, for a player of each grade, how many have been
	;cleared, the last for all past it: the +plan of the first level and of
	;the last, those between going from the one to the other, (board-plan).
	;All of a stack are as many cells across, so a hole is over the start
	;of the next
	*board_grades* '(
		((7 0 0 1 0 1 1 1 0 20 5 0 0 0 0 0 0 0 0 0 0 0 0 0 0 :nil) (7 2 1 4 1 2 3 1 0 32 6 1 1 1 1 1 1 0 1 1 1 1 1 1 1 :t))
		((9 0 1 2 0 1 1 1 0 28 6 1 0 1 0 1 0 0 1 1 1 1 0 1 1 :nil) (9 1 2 6 2 2 4 2 0 48 7 1 2 1 1 2 1 1 2 1 2 2 3 2 1 :t))
		((11 1 1 3 0 2 2 1 0 40 7 1 1 1 1 1 1 1 1 1 2 1 0 2 1 :nil) (11 2 2 8 2 3 5 2 0 70 8 2 3 2 2 2 2 1 2 2 4 4 3 3 2 :t))
		((13 1 1 4 1 2 2 1 0 60 8 1 2 1 1 1 1 1 2 1 2 2 1 2 1 :nil) (13 2 2 10 3 4 6 2 0 100 9 3 4 2 2 3 3 1 3 2 5 5 3 3 3 :t))
		((15 1 1 5 1 3 2 1 0 90 9 2 2 1 1 2 2 1 2 1 3 2 1 3 2 :nil) (15 2 3 12 3 5 7 2 0 140 9 4 5 3 3 4 4 2 4 3 6 6 4 4 3 :t)))
	;the first level of all, of a player who has cleared none: its two
	;worlds are the same, (board-alike?), so a switch seems to do nothing
	*board_first* '(7 0 0 0 0 1 0 1 0 26 6 0 0 0 0 0 0 0 0 0 0 0 0 0 0 :nil)
	;how many levels a stack is, the first the ball may be stuck in, whose
	;switches run out, and how many more it has than what ends a try
	+board_levels 10 +board_hard 6 +board_spare 1
	;how many levels that will do are made for one, and the most made in all
	+make_goods 6 +make_tries 600
	;the fewest switches one whose switches run out starts with
	+make_fewest 2
	;the most cells and turns there are in a furnace
	+make_hot 5
	;one level in so many has its hole as near its start as there is one with
	;a long way to it, the rest as far across the board
	+make_tease 3
	;and a hole is one of the furthest or the nearest cells from its start,
	;one in so many of all there are
	+make_across 6 +make_nearest 8
	;the least span whose keys may be before an earlier lock than the one
	;before their gate, and are of the furthest from it, so many to pick of
	+make_far 11 +make_furthest 6
	;how many cells of the way through are in a room, all walls round it but
	;for a door to the next, so a switch is no way by any of them
	+make_room 8
	;how many times a way through is bulged at the most, how long a stretch
	;of it is and how far out, and how long a branch off it
	+make_bulges 300 +make_run 6 +make_out 4 +make_branch 12
	;the fewest cells of a tunnel, the one it is gone into from too
	+make_tunnel 4
	;one more than the most magnets there are in a row
	+make_row 6
	;how many cells past a wind have no pit off the way, for a ball is fast
	;there, and slides if it is wet
	+make_clear 4
	;the fewest and the most cells a bridge is long
	+make_span 2 +make_span_most 5
	;and how far a spring flings the ball
	+make_fling 2 +make_fling_most 3
	;and a flipper bats it
	+make_bat 3 +make_bat_most 6)

;module
(env-push)

(defun make-least (plan)
	; (make-least plan) -> num
	;the fewest cells the shortest way of a level may roll over: a board's
	;width, or half the most steps it may be if that is more
	(max (first plan) (/ (elem-get plan +plan_way) 2)))

(defun route-rolls (route)
	; (route-rolls route) -> num
	;how many steps of a way are not switches
	(- (length route) (length (filter (# (= %0 +go_flip)) route))))

(defun cell-part (w cell)
	; (cell-part w cell) -> num
	;which of the nine parts of a board, three across and three down, it is in
	(+ (* (/ (* (/ cell w) 3) w) 3) (/ (* (% cell w) 3) w)))

(defun count-bits (val)
	; (count-bits val) -> num
	(defq n 0)
	(while (/= val 0) (setq n (+ n (logand val 1)) val (>> val 1)))
	n)

(defun route-cells (board route)
	; (route-cells board route) -> (cell ...)
	;the cells a way through goes to
	(defq w (first board) cell (elem-get board +board_start) world (elem-get board +board_world) on (board-on board) cells (list cell))
	(each (lambda (step)
			(if (= step +go_flip) (setq world (logxor world +side_both))
				(setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (= (first item) +trick_gap) (setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (item-sends? item) (bits? (elem-get item +item_world) world)
				(setq cell (elem-get item +item_to) world (elem-get item +item_there)))
			(push cells cell))
		route)
	cells)

(defun route-cover (board route)
	; (route-cover board route) -> num
	;how many of the nine parts of a board, (cell-part), a way through goes
	;over
	(count-bits (reduce (# (logior %0 (<< 1 (cell-part (first board) %1)))) (route-cells board route) 0)))

(defun make-pick (n)
	; (make-pick n) -> num
	;a number from 0 to n less one, the next of the level's
	(bind '(r s) (rnd-next rnd))
	(setq rnd s)
	(n2i (* r (n2d n))))

(defun make-one (seq)
	; (make-one seq) -> :nil | elem
	;one of a sequence, any as likely
	(if (nempty? seq) (elem-get seq (make-pick (length seq)))))

(defun make-side ()
	; (make-side) -> world
	;the one world or the other
	(if (= (make-pick 2) 0) +side_light +side_dark))

(defun ways-all (w)
	; (ways-all w) -> ((way ...) ...)
	;the ways from each cell of a board that stay on it
	(map! (lambda ()
			(defq x (% (!) w) y (/ (!) w))
			(filter (lambda (way)
					(case way (+go_north (> y 0)) (+go_east (< x (dec w))) (+go_south (< y (dec w))) (:t (> x 0))))
				(list +go_north +go_east +go_south +go_west)))
		'() 0 (* w w)))

(defun make-ways (cell)
	; (make-ways cell) -> (way ...)
	;the ways from a cell that stay on the board, (ways-all), not to be changed
	(elem-get cell_ways cell))

(defun make-open (cell)
	; (make-open cell) -> (way ...)
	;the ways from a cell with no wall
	(filter (# (= (wall-at walls cell %0) 0)) (make-ways cell)))

(defun make-maze (walls from on?)
	; (make-maze walls from on?)
	;walls taken out of those of a board that is all walls, from a cell, till
	;there is one way, and one only, between any two of the cells that may be
	;gone on to, (on? cell to)
	(defq trail (list from) last_way -1)
	(elem-set been from 1)
	(while (nempty? trail)
		(defq cell (last trail) ways (filter (# (defq to (cell-by w %0 cell)) (and (= (elem-get been to) 0) (on? cell to))) (make-ways cell))
			;straight on as likely as not, if it can be, for a tunnel is straight
			way (if (and (find last_way ways) (= (make-pick 2) 0)) last_way (make-one ways)) last_way way)
		(cond
			(way (wall-set walls w cell way 0)
				(push trail (setq cell (cell-by w way cell)))
				(elem-set been cell 1))
			((pop trail)))))

(defun make-all (val)
	; (make-all val) -> nums
	;a number for each side of each cell
	(fill (cap (* cells +ways) (nums)) (* cells +ways) val))

(defun make-flood (from shut)
	; (make-flood from shut) -> (nums nums)
	;the cells that can be come to from one with none of those shut gone
	;through, in order, those furthest last, and of every cell the one
	;before it, -1 not come to
	(defq out (nums from) before (fill (cap cells (nums)) cells -1) i 0)
	(elem-set before from from)
	(while (< i (length out))
		(defq cell (elem-get out i))
		(each (lambda (way)
				(defq on (cell-by w way cell))
				(when (and (= (elem-get before on) -1) (not (find on shut)))
					(elem-set before on cell)
					(push out on)))
			(make-open cell))
		(++ i))
	(list out before))

(defun make-way (from to)
	; (make-way from to) -> way
	;the way from a cell to one next to it
	(find (- to from) (list (neg w) 1 w -1)))

(defun make-other ()
	; (make-other) -> walls
	;the other world's maze: another in each room of the first, the same as it
	;from one room to another and by a gap
	(defq been (fill (cap cells (nums)) cells 0) other (make-all +side_both))
	(each! (lambda ()
			(defq from (!))
			(and (= (elem-get been from) 0) (/= (elem-get rooms from) -1)
				(make-maze other from (# (= (elem-get rooms %0) (elem-get rooms %1))))))
		'() 0 cells)
	other)

(defun make-cut (walls from to)
	; (make-cut walls from to)
	;a wall across the way between two cells of a world, if there is one
	(defq before (second (make-flood from '())) trail (list to))
	(when (and (/= from to) (/= (elem-get before to) -1))
		(while (/= (last trail) from) (push trail (elem-get before (last trail))))
		;never from one room to another, nor by a gap
		(when (defq at (make-one (filter (# (= (elem-get rooms (elem-get trail %0)) (elem-get rooms (elem-get trail (inc %0))))) (map! (const !) '() 0 (dec (length trail))))))
			(defq cell (elem-get trail at))
			(wall-set walls w cell (make-way cell (elem-get trail (inc at))) +side_both))))

(defun make-worlds ()
	; (make-worlds)
	;the walls of the maze made those of two
	(defq other (make-other) sides (if (= (make-pick 2) 0) (list +side_light +side_dark) (list +side_dark +side_light)))
	(each (lambda (walls)
			;the way through all of a room cut first, then from anywhere on it
			(times (+ cuts (/ count_rooms 2))
				(defq cell (make-one path) room (elem-get rooms cell) mine (filter (# (= (elem-get rooms %0) room)) path))
				(unless (= room -1)
					(make-cut walls (if (= (!) 0) (first mine) cell) (if (= (!) 0) (last mine) (make-one (filter (# (= (elem-get rooms %0) room)) order))))))
			(times opened
				(defq cell (make-pick cells) way (make-one (make-ways cell)))
				(and (/= (elem-get rooms cell) -1) (= (elem-get rooms cell) (elem-get rooms (cell-by w way cell)))
					(wall-set walls w cell way 0))))
		(list walls other))
	(each! (lambda ()
			(defq i (!) cell (/ i +ways) way (% i +ways) val (elem-get walls i))
			(when (find way (make-ways cell))
				(defq room (elem-get rooms cell))
				(elem-set walls i (cond
					((and (/= room -1) (= room (elem-get rooms (cell-by w way cell))))
						(+ (if (= val 0) 0 (first sides)) (if (= (elem-get other i) 0) 0 (second sides))))
					((or (= val 0) (bits? val +side_weak) (>= val +side_gate_a)) val)
					((const (bit-mask +side_light +side_dark +side_steel)))))))
		'() 0 (length walls)))

(defun tunnel-long (from)
	; (tunnel-long from) -> num
	;how many cells of the way through a tunnel would have, from that one of
	;it, 0 if none fits: straight on by no lock, with nothing on them and no
	;weak wall or gate by them, and then a turn
	(defq end (dec (length path)) n 1
		step (# (make-way (elem-get path %0) (elem-get path (inc %0))))
		goes (# (and (/= (elem-get parts (elem-get path (inc %0))) -1) (= 0 (wall-at walls (elem-get path %0) (step %0)))))
		fits (# (defq cell (elem-get path %0)) (and (= (elem-get taken cell) 0)
			(every (# (< (logand (wall-at walls cell %0) (lognot +side_both)) +side_weak)) (list +go_north +go_east +go_south +go_west)))))
	(while (and (< (+ from n) end) (goes (+ from n -1)) (= (step from) (step (+ from n -1))) (fits (+ from n))) (++ n))
	(if (and (>= n +make_tunnel) (goes (+ from n -1)) (/= (step from) (step (+ from n -1)))) n 0))

(defun make-tunnels (many)
	; (make-tunnels many) -> ((from long) ...)
	;so many tunnels kept room for on the way through, if they fit, each of
	;the longest there are
	(defq out (list))
	(times many
		(defq longs (map! (# (tunnel-long (!))) '() 0 (dec (length path))) long (reduce (const max) longs 0))
		(when (> long 0)
			(defq from (make-one (filter (# (= (elem-get longs %0) long)) (map! (const !) '() 0 (length longs)))))
			(each! (# (elem-set taken %0 1)) (list path) from (+ from long))
			(push out (list from long))))
	out)

(defun make-item (trick cell world &optional way uses to there)
	; (make-item trick cell world [way uses to there])
	;a thing put on a cell, no other put there after
	(push items (board-item trick cell world way uses to there))
	(elem-set taken cell 1))

(defun tunnel-walls (from long row)
	; (tunnel-walls from long row)
	;a tunnel's walls, in both worlds, once those have theirs: steel but for a
	;wall across its mouth in the one, and in the door out of it in the other;
	;and in it a row of magnets, if it is to have one, now in the world it is
	;gone into in and now in the other, so each switch that has one let go is
	;to the world of the next. There are an odd number, the last let go to
	;the world the door is open in
	(defq run (slice path from (+ from long)) in (make-side) way (make-way (first run) (second run)) out (make-way (last run) (elem-get path (+ from long))))
	(each! (lambda (cell)
			(defq mouth (= (!) 1))
			(each (lambda (side)
					(cond
						((= side (way-back way)) (wall-set walls w cell side (if mouth (logxor in +side_both) 0)))
						((and (= side way) (/= cell (last run))))
						((and (= side out) (= cell (last run))) (wall-set walls w cell side in))
						((wall-set walls w cell side (const (bit-mask +side_light +side_dark +side_steel))))))
				(make-ways cell)))
		(list run) 1)
	(if row
		(each! (# (make-item +trick_magnet %0 (if (= (% (!) 2) 1) in (logxor in +side_both))))
			(list run) 1 (min +make_row (- long (% long 2))))))

(defun make-tube (cell world to)
	; (make-tube cell world to)
	;a tunnel under the floor of that world, from a cell to another and back
	(make-item +trick_tunnel cell world :nil 0 to world)
	(make-item +trick_tunnel to world :nil 0 cell world))

(defun make-jump (cell world to)
	; (make-jump cell world to)
	;a jump from a cell in that world to another, into either world, and by
	;where the two are, not by a pick, half of them send back from there:
	;one that does, and is of the one world, is a tunnel
	(defq there (make-side))
	(cond
		((/= (logand (+ cell to) 1) 0)
			(make-item +trick_jump cell world :nil 0 to there)
			(elem-set taken to 1))
		((= there world) (make-tube cell world to))
		(:t (make-item +trick_jump cell world :nil 0 to there)
			(make-item +trick_jump to there :nil 0 cell world))))

(defun make-free (seq)
	; (make-free seq) -> seq
	;those cells of some with nothing on them
	(filter (# (= (elem-get taken %0) 0)) seq))

(defun make-needed ()
	; (make-needed) -> nums
	;1 for each cell a pit is not to be on: one of the way through, or what
	;something on the floor is come to by, or in the run of a wind, or next to
	;the start
	(defq needed (fill (cap cells (nums)) cells 0)
		mark (lambda (cell)
			(while (and (/= cell -1) (= (elem-get needed cell) 0))
				(elem-set needed cell 1)
				(setq cell (elem-get before cell)))))
	(each mark path)
	(each (lambda ((& cell &ignore)) (mark cell)) items)
	(each (lambda ((trick cell world way &ignore))
			(when (= trick +trick_wind)
				(times +make_clear
					(when (find way (make-ways cell))
						(setq cell (cell-by w way cell))
						(elem-set needed cell 1)))))
		items)
	(each (# (elem-set needed (cell-by w %0 start) 1)) (make-ways start))
	needed)

(defun make-pits (many)
	; (make-pits many)
	;so many pits off the way through, each next to it if there is a place,
	;so it is rolled by: where nothing on the floor is come to only over it,
	;it is not in the run of a wind, and it is not next to the start or
	;another
	(defq needed (make-needed))
	(times many
		(defq fit (filter (# (= (elem-get needed %0) 0)) (make-free order))
			;is there a way in one world at the least to it from the way through
			by (filter (lambda (cell)
					(some (# (and (find (cell-by w %0 cell) path) (< (wall-at walls cell %0) +side_both))) (make-ways cell)))
				fit))
		(when (defq cell (ifn (make-one by) (make-one fit)))
			(make-item +trick_gap cell +side_both)
			(each (# (elem-set needed (cell-by w %0 cell) 1)) (make-ways cell)))))

(defun make-bridge (joined)
	; (make-bridge joined)
	;a bridge over the walls of the one world, there and back, one of the
	;longest there is a place for: from a cell to one in line with it,
	;(joined cell to), a wall for each of its ramps to go up over, so none is
	;rolled into from behind, and nothing on the floor under it, then or after
	(defq spans (list)
		;is there a wall there in a world, and one to stay
		over (# (and (bits? %0 %1) (not (bits? %0 +side_weak)) (< %0 +side_gate_a)))
		free (make-free order))
	(each (lambda (cell)
			(each (lambda (way on left)
					(when (/= 0 (defq near (logand (wall-at walls cell way) (const (bit-mask +side_light +side_dark)))))
						(defq val (wall-at walls cell way) n 1 to (+ cell on))
						;as far as there is nothing on the floor
						(while (and (<= n (min left +make_span_most)) (= (elem-get taken to) 0))
							(and (>= n +make_span) (/= 0 (logand near (wall-at walls to (way-back way)))) (joined cell to)
								(each (lambda (world)
										(and (over val world) (over (wall-at walls to (way-back way)) world)
											(push spans (list n cell on world))))
									(list +side_light +side_dark)))
							(++ n) (setq to (+ to on)))))
				(list +go_east +go_south) (list 1 w) (list (- w 1 (% cell w)) (- h 1 (/ cell w)))))
		free)
	(when (nempty? spans)
		(bind '(n cell on world) (elem-get (sort spans (# (- (first %1) (first %0)))) (make-pick (min 6 (length spans)))))
		(defq to (+ cell (* n on)))
		(make-item +trick_bridge cell world :nil 0 to world)
		(make-item +trick_bridge to world :nil 0 cell world)
		(each (# (elem-set taken (+ cell (* on %0)) 1)) (map! (const !) '() 0 (inc n)))))

(defun make-spring (joined)
	; (make-spring joined)
	;a spring, if there is a place for one: by a wall of its own world that is
	;to stay, and over it to a cell in line with it that it may send to,
	;(joined cell to)
	(defq flings (list))
	(each (lambda (cell)
			(each (lambda (way)
					(defq val (wall-at walls cell way) n 0 to cell)
					(and (/= val 0) (not (bits? val +side_weak)) (< val +side_gate_a)
						(while (and (< n +make_fling_most) (find way (make-ways to)))
							(++ n) (setq to (cell-by w way to))
							(and (>= n +make_fling) (= (elem-get taken to) 0) (joined cell to)
								(each (# (if (bits? val %0) (push flings (list cell way to %0)))) (list +side_light +side_dark))))))
				(make-ways cell)))
		(make-free order))
	(when (nempty? flings)
		(bind '(cell way to world) (make-one flings))
		(make-item +trick_spring cell world way 0 to world)
		(elem-set taken to 1)))

(defun make-flipper (joined)
	; (make-flipper joined)
	;a flipper, if there is a place for one: at the end of a clear run in its
	;own world, nothing on it but pits, one of the longest there are, that it
	;bats the ball along, to a cell it may send to, (joined cell to)
	(defq runs (list))
	(each (lambda (cell)
			(each (lambda (way)
					(each (lambda (world)
							(defq n 0 to cell)
							(while (and (< n +make_bat_most) (not (wall-stops? walls to way world)) (find way (make-ways to))
									(or (= (elem-get taken (defq next (cell-by w way to))) 0)
										(some (# (and (= (first %0) +trick_gap) (= (elem-get %0 +item_cell) next))) items)))
								(++ n) (setq to next)
								(and (>= n +make_bat) (= (elem-get taken to) 0) (joined cell to)
									(push runs (list n cell way to world)))))
						(list +side_light +side_dark)))
				(make-ways cell)))
		(make-free order))
	(when (nempty? runs)
		(bind '(n cell way to world) (elem-get (sort runs (# (- (first %1) (first %0)))) (make-pick (min 6 (length runs)))))
		(make-item +trick_flipper cell world way 0 to world)
		(elem-set taken to 1)))

(defun make-furnace (world)
	; (make-furnace world) -> :t | :nil
	;a furnace in a world, if there is a place for one: a stretch of the way
	;through, as long as it may be, with nothing on the floor, that may be
	;rolled along from end to end in that world, and is not on from another.
	;A turn in it takes a ball as long as a cell or more, so with one it is
	;the shorter for it
	(defq hot? (lambda (i) (and (<= 0 i) (< i (length path)) (some (# (and (= (first %0) +trick_furnace) (= (elem-get %0 +item_cell) (elem-get path i)))) items))))
	(some (lambda (long)
			(defq fit (list))
			(each! (lambda ()
					(defq from (!) cells_in (slice path from (+ from long)) ways (map (const make-way) (most cells_in) (rest cells_in)))
					(and (every (# (= (elem-get taken %0) 0)) cells_in)
						(every (# (= 0 (logand (wall-at walls %0 %1) (logior world (const (bit-mask +side_weak +side_gate_a +side_gate_b +side_gate_c)))))) (most cells_in) ways)
						(<= (+ long (length (filter (const identity) (map (const /=) (most ways) (rest ways))))) +make_hot)
						(not (hot? (dec from))) (not (hot? (+ from long)))
						(push fit cells_in)))
				'() 0 (max 0 (- (length path) long -1)))
			(when (nempty? fit)
				(each (# (make-item +trick_furnace %0 world)) (make-one fit))
				:t))
		'(5 4 3 2)))

(defun make-through? (cell way world)
	; (make-through? cell way world) -> :t | :nil
	;is it always open from a cell that way in a world
	(= 0 (logand (wall-at walls cell way) (logior world (const (bit-mask +side_weak +side_gate_a +side_gate_b +side_gate_c))))))

(defun make-straight? (from long way world)
	; (make-straight? from long way world) -> :t | :nil
	;are so many cells of the way through, from one on, a straight passage in
	;a world, with nothing on the floor, and a wall down each side of it, or
	;one that may be put there, (make-walled): none that a ball breaks or a
	;key opens, and not where the way through comes in
	(defq cells_in (slice path from (+ from long)) come (if (> from 0) (elem-get path (dec from)) -1))
	(and (every (lambda (cell)
				(and (= (elem-get taken cell) 0)
					(every (# (and (= 0 (logand (wall-at walls cell %0) (const (bit-mask +side_weak +side_gate_a +side_gate_b +side_gate_c))))
							(or (wall-stops? walls cell %0 world) (/= (cell-by w %0 cell) come))))
						(list (logand (inc way) 3) (logand (dec way) 3)))))
			cells_in)
		(every (# (and (= way (make-way %0 %1)) (make-through? %0 way world))) (most cells_in) (rest cells_in))))

(defun make-walled (cells_in way world)
	; (make-walled cells_in way world)
	;a wall put down each side of a passage in a world, where it has none
	(each (lambda (cell)
			(each (# (defq val (wall-at walls cell %0)) (unless (bits? val world) (wall-set walls w cell %0 (logior val world))))
				(list (logand (inc way) 3) (logand (dec way) 3))))
		cells_in))

(defun make-past? (cell way)
	; (make-past? cell way) -> :t | :nil
	;may what ends a try be put next to a cell that way: with nothing on the
	;floor there, and off the way through
	(and (find way (make-ways cell)) (= (elem-get taken (defq to (cell-by w way cell))) 0) (not (find to path))
		(= 0 (logand (wall-at walls cell way) (const (bit-mask +side_weak +side_steel +side_gate_a +side_gate_b +side_gate_c))))))

(defun make-past (cell way world)
	; (make-past cell way world)
	;a pit next to a cell that way if one may be, or a trap of that world,
	;(make-past?), the wall gone, for a ball that rolls off down a slope
	(defq to (cell-by w way cell) val (wall-at walls cell way))
	(cond
		((and (= (elem-get (make-needed) to) 0)
				(notany (lambda ((trick at &ignore)) (and (= trick +trick_gap) (find at (map (# (cell-by w %0 to)) (make-ways to))))) items))
			(wall-set walls w cell way 0)
			(make-item +trick_gap to +side_both))
		(:t (wall-set walls w cell way (logand val (logxor +side_both world)))
			(make-item +trick_trap to world))))

(defun make-slope (world)
	; (make-slope world) -> :t | :nil
	;a slope in a world, if there is a place for one: a stretch of the way
	;through, as long as it may be, (make-straight?), that is not on from
	;another; and one or two things that end a try along the low side of it,
	;if they may be, for a ball that is not held against it
	(defq leans? (lambda (i) (and (<= 0 i) (< i (length path)) (some (# (and (= (first %0) +trick_slope) (= (elem-get %0 +item_cell) (elem-get path i)))) items))))
	(some (lambda (long)
			(defq fit (list))
			(each! (lambda ()
					(defq from (!) cells_in (slice path from (+ from long)) way (make-way (first cells_in) (second cells_in)))
					(and (make-straight? from long way world) (not (leans? (dec from))) (not (leans? (+ from long)))
						(each (# (defq low (logand (+ way %0) 3)) (push fit (list way cells_in low (filter (# (make-past? %0 low)) cells_in)))) '(1 3))))
				'() 0 (max 0 (- (length path) long -1)))
			(when (nempty? fit)
				(bind '(way cells_in low by) (ifn (make-one (filter (# (nempty? (elem-get %0 3))) fit)) (make-one fit)))
				(make-walled cells_in way world)
				(each (# (make-item +trick_slope %0 world low)) cells_in)
				(times (min 2 (length by))
					(defq cell (make-one by))
					(setq by (filter (# (/= %0 cell)) by))
					(make-past cell low world))
				:t))
		'(4 3 2)))

(defun make-chute (world)
	; (make-chute world) -> :t | :nil
	;a chute in a world, if there is a place for one: a straight of the way
	;through, walled as a slope is, down to where the way turns off, and
	;straight on from there, for a ball that does not brake, a pit if one may
	;be, or what ends a try in that world, if it is off the way through
	(defq fits (lambda (long)
			(defq fit (list))
			(each! (lambda ()
					(defq from (!) cells_in (slice path from (+ from long)) foot (elem-get path (+ from long)) way (make-way (first cells_in) (second cells_in)))
					(and (= way (make-way (last cells_in) foot)) (/= way (make-way foot (elem-get path (+ from long 1)))) (= (elem-get taken foot) 0)
						(make-through? (last cells_in) way world) (make-straight? from long way world)
						(push fit (list way cells_in foot))))
				'() 0 (max 0 (- (length path) long 1)))
			fit)
		all (cat (fits 3) (fits 2)) deep (filter (lambda ((way & foot)) (make-past? foot way)) all))
	(when (defq picked (ifn (make-one deep) (make-one all)))
		(bind '(way cells_in foot) picked)
		(make-walled cells_in way world)
		(each (# (make-item +trick_chute %0 world way)) cells_in)
		(if (make-past? foot way) (make-past foot way world))
		:t))

(defun make-timed (trick world)
	; (make-timed trick world) -> :t | :nil
	;a crusher or a laser in a world, if there is a place for one: where the
	;way through runs straight on, for a crusher between two walls it has
	;there, and nothing is on the floor, nor on that of the cells before and
	;after, where it is waited for, but what is only to be taken
	(defq fit (list)
		calm (lambda (cell) (or (= (elem-get taken cell) 0)
			(some (# (and (= (elem-get %0 +item_cell) cell) (or (<= +trick_power_first (first %0) +trick_power_last) (<= +trick_fill (first %0) +trick_help)))) items))))
	(each! (lambda (from cell to)
			(defq way (make-way from cell) free (# (= 0 (logand (wall-at walls %0 %1) (logior world (const (bit-mask +side_weak +side_gate_a +side_gate_b +side_gate_c)))))))
			(and (= way (make-way cell to)) (= 0 (elem-get taken cell)) (calm from) (calm to)
				(or (= trick +trick_laser) (and (wall-stops? walls cell (logand (inc way) 3) world) (wall-stops? walls cell (logand (dec way) 3) world)))
				(free from way) (free cell way)
				(push fit (list from cell to way))))
		(list path (rest path) (rest (rest path))))
	(when (nempty? fit)
		(bind '(from cell to way) (make-one fit))
		;the way its passage goes, down the board or across
		(make-item trick cell world (if (or (= way +go_north) (= way +go_south)) +go_north +go_east))
		(elem-set taken from 1)
		(elem-set taken to 1)
		:t))

(defun lock-jump (at)
	; (lock-jump at) -> :nil | lock
	;now and then, a wall across the way that only a jump goes past
	(when (and (> jumps 0) (= (make-pick 3) 0))
		(wall-set walls w (elem-get path at) (make-way (elem-get path at) (elem-get path (inc at))) +side_both)
		(list +trick_jump)))

(defun lock-gap (at)
	; (lock-gap at) -> :nil | lock
	;a gap, near there, where the way runs straight and nothing turns off it:
	;as likely as not a wind before it throws the ball over, in the one
	;world, and if not speed is wanted, and nothing is before it
	(when (defq gap (some! (lambda ()
				(defq k (!) cell (elem-get path k) way (make-way (elem-get path (dec k)) cell))
				(and (= (length (make-open cell)) 2) (some! (# (= (elem-get taken %0) 0)) (list path) :t (- k 2) (+ k 2))
					(= way (make-way (elem-get path (- k 2)) (elem-get path (dec k))) (make-way cell (elem-get path (inc k)))) k))
			'() :nil (max 2 (- at 2)) (min (+ at 3) (dec (length path)))))
		(make-item +trick_gap (elem-get path gap) +side_both)
		(elem-set taken (elem-get path (inc gap)) 1)
		(defq run (elem-get path (dec gap)) throw (and (= (elem-get taken run) 0) (= (make-pick 2) 0)))
		(if throw (make-item +trick_wind run (make-side) (make-way run (elem-get path gap))) (elem-set taken run 1))
		(list (if throw +trick_wind +trick_speed))))

(defun lock-weak (at)
	; (lock-weak at) -> lock
	;a weak wall
	(defq cell (elem-get path at))
	(wall-set walls w cell (make-way cell (elem-get path (inc at))) (const (bit-mask +side_light +side_dark +side_weak)))
	(list +trick_heavy))

(defun lock-gate (at)
	; (lock-gate at) -> lock
	;a gate, and which it is, of those there are so far
	(defq cell (elem-get path at) which gated)
	(wall-set walls w cell (make-way cell (elem-get path (inc at))) (wall-gate which))
	(setq gated (inc gated))
	(list +trick_key which))

(defun make-key (which part)
	; (make-key which part)
	;the key of a gate, in one world or the other, somewhere before it: where
	;the way to it comes last, or, on a big board, anywhere before that and
	;one of those furthest from it
	(defq gate (some! (# (if (= (wall-at walls %0 +go_north) (wall-gate which)) %0 (if (= (wall-at walls %0 +go_west) (wall-gate which)) %0))) (list order))
		from (if (>= w +make_far) (make-pick (inc part)) part)
		off (# (+ (abs (- (% %0 w) (% gate w))) (abs (- (/ %0 w) (/ gate w)))))
		cells_in (make-free (filter (# (= (elem-get parts %0) from)) order)))
	(if (>= w +make_far) (setq cells_in (sort cells_in (# (- (off %1) (off %0)))) cells_in (slice cells_in 0 (min +make_furthest (length cells_in)))))
	(if (defq cell (make-one cells_in))
		(make-item +trick_key cell (if (= (make-pick 4) 0) +side_light +side_dark) which)))

;the locks there are, each (lock at) -> :nil | (trick [which]): one put across
;the way through near the cell so far along it, and the trick that goes past
;it, a wind if that is there already; :nil if it does not fit there. The first
;that does is the one
(defq *make_locks* (list (const lock-jump) (const lock-gap) (const lock-weak)))

(defun make-lock (at left)
	; (make-lock at left) -> lock
	;a gate, as likely as there are of them to come, or another
	(if (< (make-pick left) (- gates gated)) (lock-gate at) (some (# (apply %0 (list at))) *make_locks*)))

(defun make-winds ()
	; (make-winds)
	;the way each wind blows opened in its own world, for one into a wall
	;sends the ball back the other way: a wind into the box's edge, or steel
	;or a weak wall or a gate, is taken away. So is one to a cell that ends a try in
	;that world, no way to be sent with no say in it
	(setq items (filter (lambda ((trick cell world way &ignore))
			(or (/= trick +trick_wind)
				(when (find way (make-ways cell))
					(defq val (wall-at walls cell way) to (cell-by w way cell))
					(unless (or (> val +side_both)
							(some (# (and (= (elem-get %0 +item_cell) to) (item-ends? %0) (bits? (elem-get %0 +item_world) world))) items))
						(wall-set walls w cell way (logand val (logxor +side_both world)))
						:t))))
		items)))

(defun make-parts ()
	; (make-parts) -> (nums num)
	;which part of the maze each cell is in, -1 a gap's, those the way comes
	;to first the least, and how many there are
	(defq out (fill (cap cells (nums)) cells -1) n 0)
	(each (lambda (from)
			(when (and (= (elem-get out from) -1) (not (find from gaps)))
				(each (# (elem-set out %0 n)) (first (make-flood from gaps)))
				(++ n)))
		path)
	(list out n))

(defun way-been (way_cells)
	; (way-been way_cells) -> num
	;which of the nine parts of the board some cells are in, a bit each
	(reduce (# (logior %0 (<< 1 (cell-part w %1)))) way_cells 0))

(defun make-line (from to)
	; (make-line from to) -> (cell ...)
	;the cells from one to another, across and then down or down and then
	;across
	(defq out (list from) x (- (% to w) (% from w)) y (- (/ to w) (/ from w))
		across (list (abs x) (if (< x 0) +go_west +go_east)) down (list (abs y) (if (< y 0) +go_north +go_south)))
	(each (lambda ((n way)) (times n (push out (cell-by w way (last out)))))
		(if (= (make-pick 2) 0) (list across down) (list down across)))
	out)

(defun make-path (least long_most cover)
	; (make-path least long_most cover) -> (cell ...)
	;a way from the start to the hole, laid before there is a maze round it:
	;a line, and then a stretch of it that runs straight put out to a side,
	;time and again. First each goes as far as a part of the board the way is
	;not in yet, till it is in as many as is asked, and then any will do, till
	;it is of a length picked from the shorter half of those it may be
	(defq path (make-line start hole) used (fill (cap cells (nums)) cells 0) want (+ least (make-pick (inc (/ (- long_most least) 2)))) tries 0
		been (way-been path) wide (/ (+ w 2) 3))
	(each (# (elem-set used %0 1)) path)
	(while (and (< (++ tries) +make_bulges) (or (defq short (< (count-bits been) cover)) (< (dec (length path)) want)))
		(defq i (make-pick (dec (length path))) way (make-way (elem-get path i) (elem-get path (inc i))) n 1 long (inc (make-pick +make_run))
			side (logand (+ way (if (= (make-pick 2) 0) 1 3)) 3))
		(while (and (< n long) (< (+ i n 1) (length path)) (= way (make-way (elem-get path (+ i n)) (elem-get path (+ i n 1))))) (++ n))
		;how far out it can go, all of it, and is to
		(defq run (slice path i (+ i n 1)) outs (list) far (min (if short (* 2 wide) (inc (make-pick +make_out))) (/ (- long_most (dec (length path))) 2)) there :nil)
		(while (and (> far 0) (not there) (every (# (and (find side (make-ways %0)) (= (elem-get used (cell-by w side %0)) 0))) run))
			(setq far (dec far) run (map (# (cell-by w side %0)) run) there (and short (/= (logior been (way-been run)) been)))
			(push outs run))
		(when (and (nempty? outs) (or there (not short)))
			(defq lefts (map (const first) outs) rights (map (const last) outs))
			(setq path (cat (slice path 0 (inc i)) lefts (slice run 1 -2) (reverse rights) (slice path (+ i n) -1)) been (way-been path))
			(fill used cells 0)
			(each (# (elem-set used %0 1)) path)))
	path)

(defun make-grown (path)
	; (make-grown path) -> walls
	;a maze round a way through, one way and no more between any two of its
	;cells: from any of those there are a branch is grown, a few cells long,
	;straight on as likely as not, till no cell is left
	(defq walls (make-all +side_both) been (fill (cap cells (nums)) cells 0) live (cat path))
	(each (# (elem-set been %0 1)) path)
	(each! (lambda (from to) (wall-set walls w from (make-way from to) 0)) (list (most path) (rest path)))
	(while (nempty? live)
		(defq i (make-pick (length live)) cell (elem-get live i) left (inc (make-pick +make_branch)) last_way -1 grew :nil)
		(while (and (> left 0) (nempty? (defq ways (filter (# (= (elem-get been (cell-by w %0 cell)) 0)) (make-ways cell)))))
			(defq way (if (and (find last_way ways) (= (make-pick 2) 0)) last_way (make-one ways)))
			(wall-set walls w cell way 0)
			(setq cell (cell-by w way cell) last_way way grew :t left (dec left))
			(elem-set been cell 1)
			(push live cell))
		;nowhere to go from there
		(unless grew
			(elem-set live i (last live))
			(pop live)))
	walls)

(defun board-open? (board &optional groups)
	; (board-open? board [groups]) -> :t | :nil
	;may there be a way to the hole, were every gate open, every power had
	;and the switches without end: by the walls of the two worlds and what
	;ends a try alone. If not, (board-solve) would find none either, and
	;would be long about it. With groups, a number for each cell, -1 none, as
	;if all of a group could be come to in a world from any of it there: so of
	;a board that is not done, whose bridges and the like, that join only
	;those of a group, are yet to come, there is no way if this says there is none
	(enum-bind +board board w h start hole walls)
	(defq on (board-on board) been (fill (cap (* w h 4) (nums)) (* w h 4) 0) i 0 out (list) joined_up (list)
		;to a cell, or to a world there: what would end a try is asleep then
		come (lambda (cell world &optional flipped)
			(defq item (elem-get on cell) here (and item (bits? (elem-get item +item_world) world)))
			(cond
				((and here (item-ends? item)) (if flipped (seen cell world)))
				((and here (item-sends? item)) (seen (elem-get item +item_to) (elem-get item +item_there)))
				(:t (seen cell world))))
		seen (lambda (cell world)
			(when (= (elem-get been (defq at (+ (* cell 4) world))) 0)
				(elem-set been at 1)
				(push out at)
				(when (and groups (/= (defq group (elem-get groups cell)) -1) (not (find (defq one (+ (* group 4) world)) joined_up)))
					(push joined_up one)
					(each! (# (if (= %0 group) (seen (!) world))) (list groups))))))
	(seen start (elem-get board +board_world))
	(while (and (< i (length out)) (= (elem-get been (+ (* hole 4) +side_light)) (elem-get been (+ (* hole 4) +side_dark)) 0))
		(defq at (elem-get out i) cell (/ at 4) world (% at 4))
		(come cell (logxor world +side_both) :t)
		(each (lambda (way)
				(defq val (wall-at walls cell way))
				(when (or (= 0 (logand val world)) (/= 0 (logand val (const (bit-mask +side_weak +side_gate_a +side_gate_b +side_gate_c)))))
					(defq to (cell-by w way cell))
					;over a pit, but into it if a wall is past it
					(and (defq item (elem-get on to)) (= (first item) +trick_gap)
						(setq to (if (= 0 (logand (wall-at walls to way) world)) (cell-by w way to))))
					(if to (come to world))))
			(list +go_north +go_east +go_south +go_west))
		(++ i))
	(< i (length out)))

(defun board-try (plan rnd start hole world_in)
	; (board-try plan rnd start hole world_in) -> :nil | (board doors)
	;a likely level, of a +plan and a seed, from that cell to that, begun in
	;that world, :nil if the way there is not one that will do, or there was
	;no room for even one of the tunnels it is to have, and the cells those
	;are left from
	(bind '(w locks gates deadlies jumps opened cuts uses switches way cover tunnels glues tubes bridges pits magnets rows springs flippers crushers lasers furnaces slopes chutes &ignore) plan)
	(defq h w cells (* w h) gated 0 locks (+ locks gates) walls :nil order :nil before :nil
		items (list) taken (fill (cap cells (nums)) cells 0) path (list))
	;the way through, no longer than will do, the switches and what is gone
	;round to come, nor so short or too near for its locks, and then a maze
	;round it
	(defq most (/ (* way 3) 4) least (min (dec most) (max locks (make-least plan))) path (make-path least most cover))
	(when (and (<= least (dec (length path)) most) (>= (count-bits (way-been path)) cover))
	(setq walls (make-grown path))
	(bind '(order before) (make-flood start '()))
	(elem-set taken start 1)
	(elem-set taken hole 1)
	;the locks, evenly along the way, and the powers they need
	(defq locked (map! (lambda () (make-lock (/ (* (inc (!)) (dec (length path))) (inc locks)) (- locks (!)))) '() 0 locks)
		gaps (map (# (elem-get %0 +item_cell)) (filter (# (= (elem-get %0 +item_trick) +trick_gap)) items))
		;which part of the maze each cell is in, how many locks are before
		;it, a gap in none, and how many parts there are
		parts :nil count_parts 0 rooms :nil count_rooms 0)
	(bind '(parts count_parts) (make-parts))
	;and which room, the doors along the way shut while they are found
	(defq doors (filter (# (= (wall-at walls (elem-get path %0) (make-way (elem-get path %0) (elem-get path (inc %0)))) 0))
			(map! (# (* (inc (!)) +make_room)) '() 0 (/ (- (length path) 2) +make_room)))
		hang (lambda (val) (each (# (wall-set walls w (elem-get path %0) (make-way (elem-get path %0) (elem-get path (inc %0))) val)) doors)))
	(hang +side_both)
	(bind '(rooms count_rooms) (make-parts))
	(hang 0)
	(defq bored (make-tunnels tunnels)
		;how far along the way through what a cell is on turns off it, and
		;are two of a room, and both before each tunnel or both after it, so
		;that to be sent from one to the other goes by none
		alongs (reduce (lambda (out cell)
				(if (= (elem-get out cell) -1) (elem-set out cell (elem-get out (elem-get before cell))) out))
			order (reduce! (# (elem-set %0 %1 (!))) (list path) (fill (cap cells (nums)) cells -1)))
		joined (lambda (cell to)
			(and (= (elem-get rooms to) (elem-get rooms cell))
				(or (empty? bored) (progn (defq a (elem-get alongs cell) b (elem-get alongs to))
					(every (lambda ((from long)) (or (< (max a b) from) (>= (min a b) (+ from long)))) bored))))))
	(each (lambda ((want &optional which))
			(defq k (!) cells_in (make-free (filter (# (= (elem-get parts %0) k)) order))
				ends_in (filter (# (= (length (make-open %0)) 1)) cells_in)
				world (if (= (make-pick 4) 0) +side_light +side_dark))
			(if which (make-key which k))
			(and (not which) (/= want +trick_wind) (defq cell (ifn (make-one ends_in) (make-one cells_in)))
				(if (= want +trick_jump)
					;into the next part, in either world
					(when (defq to (make-one (make-free (filter (# (= (elem-get parts %0) (inc k))) order))))
						(make-jump cell world to))
					(make-item want cell world :nil (inc (make-pick uses))))))
		locked)
	;what ends a try, on the way through, now in one world and now the other
	(defq world (make-side))
	(each! (lambda ()
			(when (defq cell (make-one (make-free (slice path (/ (* (!) (length path)) deadlies) (/ (* (inc (!)) (length path)) deadlies)))))
				(make-item (if (= (make-pick 2) 0) +trick_trap +trick_enemy) cell world)
				(setq world (logxor world +side_both))))
		'() 0 deadlies)
	;magnets, on the way through, now in one world and now the other, so it
	;is to be come to in the one they are not in, or left by it
	(times magnets
		(when (defq cell (make-one (make-free path)))
			(make-item +trick_magnet cell world)
			(setq world (logxor world +side_both))))
	;winds along the way through, one for each lock and one more, but where
	;the two worlds are the same
	(times (if (> cuts 0) (inc locks) 0)
		(defq i (make-pick (dec (length path))) at (elem-get path i))
		(and (= (elem-get taken at) 0) (/= (elem-get parts at) -1)
			(make-item +trick_wind at (make-side) (make-way at (elem-get path (inc i))))))
	;glue, first where a run at a gap would be, in one world, so that is to
	;be made in the other, then on the way through and off it by turns
	(defq runs (filter (# (and (> cuts 0) (= (make-pick 2) 0) (not (some (lambda ((& cell &ignore)) (= cell %0)) items))))
		(map (# (elem-get path (dec (find %0 path)))) gaps)))
	(each! (lambda ()
			(if (defq cell (if (< (!) (length runs)) (elem-get runs (!)) (make-one (make-free (if (= (% (!) 2) 0) path order)))))
				(make-item +trick_glue cell (make-side))))
		'() 0 glues)
	(each! (lambda ()
			;to the other world where it is, or anywhere in its own part
			(when (defq cell (make-one (make-free order)))
				(defq side (make-side) to (make-one (filter (# (and (/= %0 cell) (joined cell %0))) (make-free order))))
				(if (and to (= (make-pick 2) 0))
					(make-jump cell side to)
					(make-item +trick_jump cell side :nil 0 cell (logxor side +side_both)))))
		'() 0 jumps)
	;tunnels, each to one of the cells furthest over the board from it that
	;are in its own part, and not next to it
	(times tubes
		(when (defq cell (make-one (make-free order)))
			(defq off (# (+ (abs (- (% %0 w) (% cell w))) (abs (- (/ %0 w) (/ cell w)))))
				ends (sort (filter (# (and (> (off %0) 2) (joined cell %0))) (make-free order)) (# (- (off %1) (off %0)))))
			(if (nempty? ends) (make-tube cell (make-side) (elem-get ends (make-pick (min 3 (length ends))))))))
	;switches that run out have more to be had in every part, in each world
	(when (> switches 0)
		(each! (lambda ()
				(defq part (!))
				(each (lambda (world)
						(if (defq cell (make-one (make-free (filter (# (= (elem-get parts %0) part)) order))))
							(make-item +trick_fill cell world)))
					(list +side_light +side_dark)))
			'() 0 count_parts)
		(if (defq cell (make-one (make-free order))) (make-item +trick_drain cell +side_light)))
	(when (> cuts 0) (make-worlds) (each! (# (tunnel-walls (first %0) (second %0) (< (!) rows))) (list bored)))
	(make-winds)
	;no more laid on one there can be no way through whatever is: most of
	;those that will not do, and what is still to come is the most of the work.
	;Those of a room and between the same tunnels may be joined yet, (joined)
	(when (board-open? (list w h start hole walls items switches world_in)
			(map (lambda (room at)
					(if (some (lambda ((from long)) (and (<= from at) (< at (+ from long)))) bored) -1
						(+ (* room (inc (length bored))) (length (filter (lambda ((from long)) (>= at (+ from long))) bored)))))
				rooms alongs))
	;a help to be earned, off the way through, at a dead end if there is one,
	;where the two worlds are not the same
	(when (> cuts 0)
		(defq off (make-free (filter (# (and (/= (elem-get parts %0) -1) (not (find %0 path)))) order))
			cell (ifn (make-one (filter (# (= (length (make-open %0)) 1)) off)) (make-one off)))
		(if cell (make-item +trick_help cell (make-side))))
	(defq world (make-side))
	;chutes, as they are the hardest to find a place for, then crushers and
	;lasers by turns, and slopes, each now in the one world and now in the
	;other, and then pits, bridges, springs, flippers and furnaces, once the
	;walls are as they will be
	(defq leant (lambda (made many)
		(times many
			(or (made world) (made (logxor world +side_both)))
			(setq world (logxor world +side_both)))))
	(leant (const make-chute) chutes)
	(each! (lambda ()
			(defq turn (!))
			(each (# (when (< turn %1)
					(or (make-timed %0 world) (make-timed %0 (logxor world +side_both)))
					(setq world (logxor world +side_both))))
				(list +trick_crusher +trick_laser) (list crushers lasers)))
		'() 0 (max crushers lasers))
	(leant (const make-slope) slopes)
	(make-pits pits)
	(times bridges (make-bridge joined))
	(times springs (make-spring joined))
	(times flippers (make-flipper joined))
	(times furnaces (or (make-furnace (make-side)) (make-furnace +side_light) (make-furnace +side_dark)))
	(if (or (= tunnels 0) (nempty? bored)) (list (list w h start hole walls items switches world_in)
		;the way through is to go by one with a row, if there are any
		(map (lambda ((from long)) (elem-get path (+ from long -1))) (if (> rows 0) (slice bored 0 (min rows (length bored))) bored)))))))

(defun board-plan (grade index)
	; (board-plan grade index) -> plan
	;how a level of a stack of a grade is
	(cond
		((= grade index 0) *board_first*)
		(:t (bind '(from to) (elem-get *board_grades* (min grade (dec (length *board_grades*)))))
			(defq hard (>= index +board_hard) plan (map (# (if (num? %0) (+ %0 (/ (* (- %1 %0) index) (dec +board_levels))) hard)) from to))
			(if hard (elem-set plan +plan_flips (+ (elem-get plan +plan_deadlies) +board_spare)))
			plan)))

(defun other-too? (board)
	; (other-too? board) -> :t | :nil
	;has a level a way through for a ball that drops to it in the world it is
	;not to begin in, as one may that went another way: with as many switches
	;as are wanted it need but switch
	(or (= (elem-get board +board_flips) 0) (first (board-solve board (board-start board (logxor (elem-get board +board_world) +side_both))))))

(defun make-tight (made way fits)
	; (make-tight made way fits) -> made
	;a level whose switches run out made to start with too few to get through
	;it, so a pad that fills them must be gone for: one more than the fewest
	;there is a way with of no more steps than that, or the fewest if that
	;one would do without; as it was if it can't be so. It is to have a way
	;from either world, as the ball may drop to it in either, and its way
	;through is still to be one that will do, (fits board route)
	(defq board (first made) play (board-start board) flips (elem-get board +board_flips) n +make_fewest least :nil
		bare (filter (# (/= (first %0) +trick_fill)) (elem-get board +board_items))
		;a try at so many, :nil if no way, and is it with none to be had
		with (lambda (n items) (task-slice)
			(defq one (elem-set (elem-set (cat board) +board_flips n) +board_items items) solved (board-solve one (elem-set (cat play) +play_flips n)))
			(and (first solved) (fits one (first solved)) (other-too? one) (list one solved (length (filter (# (= %0 +go_flip)) (first solved)))))))
	(while (and (not least) (< n flips))
		(and (defq one (with n (elem-get board +board_items))) (<= (length (first (second one))) way) (setq least n))
		(++ n))
	(defq tight (cond
		((not least) :nil)
		((not (with (inc least) bare)) (with (inc least) (elem-get board +board_items)))
		((not (with least bare)) (with least (elem-get board +board_items)))))
	(if (and tight (= (elem-get (elem-get tight +made_solved) +solved_against) 0)) tight made))

(defun board-make (seed grade index start hole world)
	; (board-make seed grade index start hole world) -> made
	;a level of a stack, a +made, from that cell to that, begun in that
	;world: of the first few
	;likely ones that will do, the one whose way through switches the most,
	;and then is the longest; and if none is as long and as short as was
	;asked, the one that rolls the furthest
	(defq plan (board-plan grade index) cell_ways (ways-all (first plan)) may_stick (elem-get plan +plan_stuck) way (elem-get plan +plan_way) both (> (elem-get plan +plan_cuts) 0) tries 0 goods 0 doors '() out_doors '() out :nil other :nil most 0 furthest 0
		;does a way through go by one of the tunnels a level has, if any
		fits (lambda (board route)
			(or (empty? doors) (some (# (find %0 (route-cells board route))) doors))))
	;a row of magnets in one level and not the next, but in the last
	(and (/= index (dec +board_levels)) (= (% (+ seed index) 2) 0) (setq plan (elem-set (cat plan) +plan_rows 0)))
	(while (and (< goods +make_goods) (< tries +make_tries))
		;the other tasks of the node have a turn between them
		(task-slice)
		(defq tried (board-try plan (rnd-hash seed (+ (* grade +board_levels) index) (++ tries)) start hole world) board (if tried (first tried)) doors (if tried (second tried)) solved (if (and board (board-open? board)) (board-solve board (board-start board)) '(:nil 0 0 0))
			route (elem-get solved +solved_route) against (elem-get solved +solved_against))
		;a ball that goes against the arrows on the way looks to be a fault
		(when (and route (= against 0)
				(fits board route)
				;where the two are the same, either will do
				(or (not both) (not (elem-get (board-solve board (board-start board) +seek_alone) +solved_route)))
				;the longest to tell, so the last
				(or may_stick (= (elem-get (board-solve board (board-start board) +seek_all) +solved_stuck) 0)))
			(defq switched (length (filter (# (= %0 +go_flip)) route)) long (length route) rolls (- long switched)
				;switches first, then how long, less than a hundred
				worth (+ (* switched 100) long))
			(cond
				((and (<= long way) (>= rolls (make-least plan)) (>= (route-cover board route) (elem-get plan +plan_cover)) (other-too? board))
					(++ goods)
					(if (> worth most) (setq most worth out (list board solved switched) out_doors doors)))
				((> rolls furthest)
					(setq furthest rolls other (list board solved switched))))))
	(and out (> (elem-get plan +plan_flips) 0) (setq doors out_doors out (make-tight out way fits)))
	(ifn (ifn out other) (throw "No level will do !" (list seed grade index))))

(defun stack-plan (name grade)
	; (stack-plan name grade) -> ((start hole world) ...)
	;where each level of the stack of a name is from and to, for a player of
	;a grade, the hole of each over the start of the next, and the world its
	;way through begins in: a player may come down to it in the other, and
	;there is a way from that as well, (other-too?). All of it is known before any is made, so each can be made with no
	;other, in any order, and all at once
	(defq seed (rnd-name-seed name) w (elem-get (board-plan grade 0) +plan_span) cells (* w w) start (% seed cells))
	(map! (lambda ()
			(defq i (!) from start
				;a hash's high bits, as its low ones go round and round
				pick (lambda (n k) (% (>> (rnd-hash-next (rnd-hash seed (+ (* grade +board_levels) i) k)) 12) n))
				apart (# (+ (abs (- (% %0 w) (% from w))) (abs (- (/ %0 w) (/ from w)))))
				near (= (pick +make_tease 101) 0)
				;the furthest across the board, or the nearest there are
				off (sort (filter (# (/= %0 from)) (map! (const !) '() 0 cells)) (# (* (if near 1 -1) (- (apart %0) (apart %1))))))
			(setq start (elem-get off (pick (/ cells (if near +make_nearest +make_across)) 102)))
			(list from start (if (or (= i 0) (= (pick 2 103) 0)) +side_light +side_dark)))
		'() 0 +board_levels))

(defun board-looks (name grade index many)
	; (board-looks name grade index many) -> (light dark)
	;which of so many looks, more than 6, the two worlds of a level of a
	;stack have: dealt two to a level from a pack of them all, shuffled by
	;the name, and that again once it is out, so none comes again till all
	;have been. What was dealt last goes to the foot of the next pack, so a
	;level has two that differ, and neither is one of the last level's. For a
	;new player, grade 0, the first level is in look 0 and no other, as its
	;two worlds are one, and that is out of the first pack
	(defq seed (rnd-name-seed name) dealt (if (= grade 0) (list 0 0) (list)) packs 0)
	(while (<= (length dealt) (inc (* index 2)))
		(defq held (slice dealt (max 0 (- (length dealt) 4)) -1)
			keys (map! (# (list (>> (rnd-hash-next (rnd-hash seed (+ (* (+ (* grade +board_levels) packs) many) (!)) 7)) 12) (!))) '() 0 many)
			pack (map (const second) (sort keys (# (- (first %0) (first %1))))))
		(setq dealt (cat dealt (filter (# (not (find %0 held))) pack) (if (= grade packs 0) '() (filter (# (find %0 held)) pack))))
		(++ packs))
	(slice dealt (* index 2) (+ (* index 2) 2)))

(defun board-level (name grade index)
	; (board-level name grade index) -> made
	;a level of the stack of a name, for a player of a grade
	(bind '(start hole world) (elem-get (stack-plan name grade) index))
	(board-make (rnd-name-seed name) grade index start hole world))

(defun board-stack (name &optional grade)
	; (board-stack name [grade]) -> (made ...)
	;the levels of the stack of a name, for a player of a grade, 0 if not
	;said, one way down through all of it, (stack-plan)
	(setd grade 0)
	(map! (# (board-level name grade (!))) '() 0 +board_levels))

;module
(export-symbols '(route-cover *board_grades* *board_first* *make_locks* +board_levels board-plan board-looks stack-plan board-open? board-level board-stack make-least route-rolls))
(env-pop)
