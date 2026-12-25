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
(import "lib/nav/maze.inc")
(import "./solve.inc")
(import "lib/math/vector.inc")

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
	;how many levels that will do are made for one, the best of them kept,
	;of a player who has cleared none, one less a grade as a level is longer
	;in the making, the fewest, and the most made in all
	+make_goods 6 +make_goods_least 2 +make_tries 600
	;the fewest switches one whose switches run out starts with
	+make_fewest 2
	;the most cells and turns there are in a furnace
	+make_hot 5
	;a hole is one of the furthest cells from its start, one in so many of all
	;there are
	+make_across 6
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

(defun route-cells (board route)
	; (route-cells board route) -> (cell ...)
	;the cells a way through goes to
	(defq w (first board) cell (elem-get board +board_start) world (elem-get board +board_world) on (board-on board) cells (list cell))
	(each (lambda (step)
			(if (= step +go_flip) (setq world (world-other world))
				(setq cell (cell-by w step cell)))
			(and (gap-at? on cell) (setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (item-is? item +trait_sends) (bits? (elem-get item +item_world) world)
				(setq cell (elem-get item +item_to) world (elem-get item +item_there)))
			(push cells cell))
		route)
	cells)

(defun route-cover (board route)
	; (route-cover board route) -> num
	;how many of the nine parts of a board, (cell-part), a way through goes
	;over
	(bitcnt (reduce (# (logior %0 (<< 1 (cell-part (first board) %1)))) (route-cells board route) 0)))

(defun make-pick (n)
	; (make-pick n) -> num
	;a number from 0 to n less one, the next of the level's
	;as (rnd-next) does it, in whole numbers
	(setq rnd (rnd-hash-next rnd))
	(>> (* (>> rnd 8) n) 23))

(defun make-one (seq)
	; (make-one seq) -> :nil | elem
	;one of a sequence, any as likely
	(if (nempty? seq) (elem-get seq (make-pick (length seq)))))

(defun make-side ()
	; (make-side) -> world
	;the one world or the other
	(if (= (make-pick 2) 0) +side_light +side_dark))

(defun make-ways (cell)
	; (make-ways cell) -> (way ...)
	;the ways from a cell that stay on the board, (ways-all), not to be changed
	(elem-get cell_ways cell))

(defun make-open (cell)
	; (make-open cell) -> (way ...)
	;the ways from a cell with no wall
	(filter (# (= (wall-at walls cell %0) 0)) (make-ways cell)))

(defun make-all (val)
	; (make-all val) -> nums
	;a number for each side of each cell
	(fill (cap (* cells +ways) (nums)) (* cells +ways) val))

;what is asked of every cell, or every way out of one, or every place on
;the way through, is asked of all of them at once: a nums with a 1 for yes
;and a 0 for no

;does each trick give, to be taken; and how far apart the ways out are in
;a (ways-hits), more than the steps of any
(defq trick_gives (reduce (# (push %0 (if (bits? (second %1) +trait_gives) 1 0))) *tricks* (nums)) +way_hits 8)

(defun ones (n)
	; (ones n) -> nums
	;a 1 for each of so many
	(slice grid_one 0 n))

(defun is-any (vals)
	; (is-any vals) -> nums
	;is each more than 0, none less
	(nums-min vals (ones (length vals))))

(defun is-none (vals)
	; (is-none vals) -> nums
	;is each 0, none less
	(nums-sub (ones (length vals)) (is-any vals)))

(defun is-num (vals n)
	; (is-num vals n) -> nums
	;is each that number
	(is-none (nums-abs (nums-sub vals (nums-scale (ones (length vals)) n)))))

(defun has-side (vals side)
	; (has-side vals side) -> nums
	;has each that one of the +side bits
	(defq each_one (ones (length vals)))
	(nums-mod (nums-div vals (nums-scale each_one side)) (nums-scale each_one 2)))

(defun may-open (vals)
	; (may-open vals) -> nums
	;is each a wall that breaks or a key opens, +side_opens
	(is-any (nums-add (has-side vals +side_weak) (nums-div vals (nums-scale (ones (length vals)) +side_gate_a)))))

(defun cells-free ()
	; (cells-free) -> nums
	;is there nothing on each cell
	(nums-sub grid_own_one taken))

(defun way-of (vals way)
	; (way-of vals way) -> nums
	;of each cell what it has that way, of those of every way out of one
	(nums-gather vals (nums-add (nums-scale grid_own +ways) (nums-scale grid_own_one way))))

(defun dead-ends ()
	; (dead-ends) -> nums
	;is there but one way out of each cell with no wall
	(defq out (nums-mul grid_inside (is-none walls)))
	(is-num (reduce (# (nums-add %0 (way-of out %1))) '(1 2 3) (way-of out 0)) 1))

(defun any-way (vals)
	; (any-way vals) -> nums
	;the most of the four of each cell, of those of every way out of one
	(reduce (# (nums-max %0 (way-of vals %1))) '(1 2 3) (way-of vals 0)))

(defun cells-off (cell)
	; (cells-off cell) -> nums
	;how far each cell is from one, across and down
	(defq wide (nums-scale grid_own_one w) off (# (nums-abs (nums-sub %0 (nums-scale grid_own_one %1)))))
	(nums-add (off (nums-mod grid_own wide) (% cell w)) (off (nums-div grid_own wide) (/ cell w))))

(defun make-free (seq)
	; (make-free seq) -> nums
	;those cells of some with nothing on them
	(nums-keep seq (nums-gather (cells-free) seq)))

(defun free-of (mask)
	; (free-of mask) -> nums
	;the cells of a mask with nothing on them, as (make-order) has them
	(nums-keep order (nums-gather (nums-mul mask (cells-free)) order)))

(defun as-list (vals)
	; (as-list vals) -> list
	;a nums as a list, that can be sorted
	(map (const identity) vals))

(defun ahead (vals n)
	; (ahead vals n) -> nums
	;of each place the one that is so many further on, 0 off the end
	(defq many (length vals) n (min n many))
	(cat (slice vals n many) (slice grid_none 0 n)))

(defun maze-adds (walls)
	; (maze-adds walls) -> nums
	;what each step in a maze of one world adds to a cell, 0 where there is
	;a wall of any kind, for (flood), and no last step
	(cat (nums-mul (nums-sub grid_one (nums-min walls grid_one)) grid_step) grid_none))

(defun make-parts ()
	; (make-parts) -> (nums num)
	;which part of the maze each cell is in, -1 a gap's, those the way comes
	;to first the least, and how many there are
	(defq flood (flood (maze-adds walls) cells) came (elem-get flood +flood_came) labels (nums) n 0)
	(each (# (elem-set came %0 -2)) gaps)
	(each (lambda (from)
			(when (= (elem-get came from) -1)
				(defq was (flood-count flood))
				(flood-from flood from)
				(times (- (flood-go flood) was) (push labels n))
				(++ n)))
		path)
	;of each cell by where in the flood it was come to, -1 one that was not
	(push labels -1)
	(defq off (nums-min (nums-max (nums-scale came -1) grid_none) grid_own_one))
	(list (nums-gather labels (nums-add (nums-mul came (nums-sub grid_own_one off)) (nums-scale off (dec (length labels))))) n))

(defun maze-walls (made)
	; (maze-walls made) -> walls
	;the walls of a maze made, (maze-dug), one in both worlds wherever it is
	;not open, and the next number of the seed for those to come
	(bind '(opened next_rnd) made)
	(setq rnd next_rnd)
	(nums-scale (nums-sub grid_one opened) +side_both))

(defun same-room ()
	; (same-room) -> nums
	;is each way out of a cell to another of the same room
	(defq mine (nums-gather rooms grid_here))
	(nums-mul (nums-mul grid_inside (is-any (nums-add mine grid_one))) (is-num (nums-sub (nums-gather rooms grid_there) mine) 0)))

(defun make-other ()
	; (make-other) -> walls
	;the other world's maze: another in each room of the first, the same as it
	;from one room to another and by a gap
	(maze-walls (maze-dug (nums-mul grid_step (same-room)) (is-none (nums-add rooms grid_own_one)) rnd)))

(defun make-order ()
	; (make-order) -> (nums nums)
	;every cell in the order they are come to from the start, those furthest
	;last, and of each the one before it, its own the start's
	(defq flood (flood-from (flood (maze-adds walls) cells) start))
	(flood-go flood)
	(defq at (nums-scale grid_own +flood_visit_size) order (nums-gather (elem-get flood +flood_visits) at)
		from (nums-max (nums-gather (elem-get flood +flood_visits) (nums-add at grid_own_one)) grid_none))
	(list order (nums-gather order (nums-gather from (elem-get flood +flood_came)))))

(defun either-adds (adds other_adds)
	; (either-adds adds other_adds) -> nums
	;the (maze-adds) of what is open in the one world or the other
	(cat (nums-mul (is-any (slice (nums-abs (nums-add adds other_adds)) 0 (length grid_step))) grid_step) grid_none))

(defun still-joined? (from to adds)
	; (still-joined? from to adds) -> :t | :nil
	;is there a way from one cell to another, (maze-adds) being what is open
	(elem-set adds (* to +ways) +flood_each)
	(defq flood (flood-from (flood adds cells) from))
	(flood-go flood)
	(/= (elem-get (elem-get flood +flood_came) to) -1))

(defun make-cut (walls adds from to other_adds)
	; (make-cut walls adds from to other_adds)
	;a wall across the way between two cells of a room of a world, if there
	;is one, never by a door of it, and out of its (maze-adds) too. It is
	;where what it parts are still joined, by way of the other world as well,
	;so no wall shuts the way there is
	(when (/= from to)
		(defq flood (flood-from (flood adds cells) from) at (* to +ways) kept (elem-get adds at) trail (list to))
		;as far as that to go to and no further
		(elem-set adds at +flood_each)
		(flood-go flood)
		(elem-set adds at kept)
		(when (/= (defq i (elem-get (elem-get flood +flood_came) to)) -1)
			(while (/= (setq i (flood-visit flood i +flood_visit_from)) -1) (push trail (flood-visit flood i +flood_visit_state)))
			(defq places (filter (# (= (elem-get rooms (elem-get trail %0)) (elem-get rooms (elem-get trail (inc %0))))) (map! (const !) '() 0 (dec (length trail)))))
			(while (defq at (make-one places))
				(defq cell (elem-get trail at) next (elem-get trail (inc at)) way (way-to w cell next))
				(wall-set adds w cell way 0)
				(cond
					((still-joined? cell next (either-adds adds other_adds))
						(wall-set walls w cell way +side_both)
						(setq places '()))
					(:t (elem-set adds (+ (* cell +ways) way) (elem-get steps way))
						(elem-set adds (+ (* next +ways) (way-back way)) (elem-get steps (way-back way)))
						(setq places (filter (# (/= %0 at)) places))))))))

(defun make-sorted (seq by many)
	; (make-sorted seq by many) -> ((cell ...) ...)
	;some cells by a number each has, 0 to many less one, those with none
	;left out
	(defq out (map! (const list) '() 0 many))
	(each (# (defq n (elem-get by %0)) (if (>= n 0) (push (elem-get out n) %0))) seq)
	out)

(defun make-worlds ()
	; (make-worlds)
	;the walls of the maze made those of two
	(defq other (make-other) sides (if (= (make-pick 2) 0) (list +side_light +side_dark) (list +side_dark +side_light))
		room_path (make-sorted path rooms count_rooms) room_cells (make-sorted order rooms count_rooms))
	(each (lambda (walls in_other)
			(defq adds (maze-adds walls) other_adds (maze-adds in_other))
			;the way through all of a room cut first, then from anywhere on it
			(times (+ cuts (/ count_rooms 2))
				(defq cell (make-one path) room (elem-get rooms cell))
				(unless (= room -1)
					(defq mine (elem-get room_path room))
					(make-cut walls adds (if (= (!) 0) (first mine) cell) (if (= (!) 0) (last mine) (make-one (elem-get room_cells room))) other_adds)))
			(times opened
				(defq cell (make-pick cells) way (make-one (make-ways cell)))
				(and (/= (elem-get rooms cell) -1) (= (elem-get rooms cell) (elem-get rooms (+ cell (elem-get steps way))))
					(wall-set walls w cell way 0))))
		(list walls other) (list other walls))
	;in a room those of each maze in its world, and those between two that
	;are to stay in both, steel, but not the box's own
	(defq in_room (same-room) solid (nums-mul (nums-sub grid_inside in_room) (nums-mul (is-any walls) (is-none (may-open walls)))))
	(setq walls (nums-add (nums-add (nums-mul in_room (nums-add (nums-scale (is-any walls) (first sides)) (nums-scale (is-any other) (second sides))))
			(nums-scale solid (const (bit-mask +side_light +side_dark +side_steel))))
		(nums-mul walls (nums-sub (nums-sub grid_one in_room) solid)))))

(defun path-table ()
	; (path-table) -> (nums ...)
	;of each place on the way through: which way it goes on and which it came
	;by; is there a next; and of each but the first and last does it go
	;straight on there, and does it turn
	(defq many (length path) goes (nums-gather grid_by_step (nums-add (nums-sub (rest path) (most path)) (nums-scale (ones (dec many)) w)))
		way_on (cat goes (nums 0)) way_in (cat (nums (first goes)) goes) is_on (cat (ones (dec many)) (nums 0))
		inner (cat (nums 0) (ones (- many 2)) (nums 0)) on_same (nums-mul inner (is-num (nums-sub way_on way_in) 0)))
	(list way_on way_in is_on on_same (nums-sub inner on_same)))

(defun path-doors (ways turn)
	; (path-doors ways turn) -> nums
	;the way out of each place on the way through, so far round from some
	;ways, by its place in the walls
	(defq each_one (ones (length path)))
	(nums-add (nums-scale path +ways) (nums-mod (nums-add ways (nums-scale each_one turn)) (nums-scale each_one +ways))))

(defun path-walls (ways turn)
	; (path-walls ways turn) -> nums
	;what wall is there, by each, (path-doors)
	(nums-gather walls (path-doors ways turn)))

(defun path-open (world)
	; (path-open world) -> nums
	;is there a next on the way through, and no wall to it in that world nor
	;one that opens or breaks, (wall-open?)
	(defq vals (path-walls way_on 0))
	(nums-mul is_on (is-none (nums-add (has-side vals world) (may-open vals)))))

(defun path-straights (world)
	; (path-straights world) -> ((nums nums nums) nums)
	;may a straight passage of two, three or four cells begin at each place of
	;the way through in a world, with nothing on the floor, and a wall down
	;each side of it, or one that may be put there, (make-walled): none that
	;a ball breaks or a key opens, and not where the way through comes in.
	;And may each be gone straight on from
	(defq open (path-open world) free (nums-gather (cells-free) path) go_on (nums-mul open on_same)
		each_one (ones (length path)) turned (nums-mod (nums-add (nums-sub way_on way_in) (nums-scale each_one +ways)) (nums-scale each_one +ways))
		shut (# (is-none (may-open (path-walls %0 %1))))
		;a side of the first, the way comes in by it if it turned so
		side (lambda (turn) (nums-mul (shut way_on turn)
			(is-any (nums-add (has-side (path-walls way_on turn) world) (is-none (is-num turned turn))))))
		later (nums-mul free (nums-mul (shut way_in 1) (shut way_in 3)))
		two (nums-mul (nums-mul (nums-mul free open) (nums-mul (side 1) (side 3))) (ahead later 1))
		three (nums-mul two (nums-mul (ahead go_on 1) (ahead later 2))))
	(list (list two three (nums-mul three (nums-mul (ahead go_on 2) (ahead later 3)))) go_on))

(defun path-past (ways turn)
	; (path-past ways turn) -> nums
	;(make-past?) of each place on the way through, so far round from some
	;ways
	(defq at (path-doors ways turn) vals (nums-gather walls at))
	(nums-mul (nums-mul (nums-gather grid_inside at)
			(nums-gather (nums-mul (cells-free) (nums-sub grid_own_one on_path)) (nums-gather grid_there at)))
		(is-none (nums-add (has-side vals +side_steel) (may-open vals)))))

(defun path-of (trick)
	; (path-of trick) -> nums
	;is each place on the way through one with that on it
	(is-num (nums-gather kinds path) trick))

(defun not-beside (vals long)
	; (not-beside vals long) -> nums
	;is a stretch so long from each place on from none of some, nor before one
	(is-none (nums-add (cat (nums 0) (most vals)) (ahead vals long))))

(defun ways-from (mask)
	; (ways-from mask) -> nums
	;the ways of a mask out of cells with nothing on them, those of a group,
	;in the order of (make-order), each its place in the walls
	(nums-keep order_ways (nums-gather
		(nums-mul mask (nums-gather (nums-mul (cells-free) (is-any (nums-add groups grid_own_one))) grid_here)) order_ways)))

(defun ways-hits (from most_n least_n goes_on lands)
	; (ways-hits from most_n least_n goes_on lands) -> nums
	;of ways out of cells, and each number of steps on from there, up to the
	;most: is it to a cell of the same group, that has a 1 in lands for the
	;last way gone, every one of them having a 1 in goes_on. Each by which
	;of the ways it is, times +way_hits, and how many steps
	(defq at from out (nums))
	(when (nempty? from)
		(defq open (ones (length from)) each_way (nums-scale (slice grid_count 0 (length from)) +way_hits) group (nums-gather groups (nums-gather grid_here from)))
		(times most_n
		(defq n (inc (!)))
		(setq open (nums-mul open (nums-gather goes_on at)))
		(when (>= n least_n)
			(defq to (nums-gather grid_there at))
			(setq out (cat out (nums-keep (nums-add each_way (nums-scale (ones (length from)) n))
				(nums-mul (nums-mul open (nums-gather lands at)) (is-num (nums-sub (nums-gather groups to) group) 0))))))
		(setq at (nums-gather grid_next at))))
	out)

(defun make-tunnels (many)
	; (make-tunnels many) -> ((from long) ...)
	;so many tunnels kept room for on the way through, if they fit, each of
	;the longest there are: straight on by no lock, with nothing on them and
	;no weak wall or gate by them, and then a turn
	(defq out (list) end (dec (length path))
		;is each open to the next, no gap; and has each no wall that opens
		goes (nums-mul (nums-mul is_on (is-none (path-walls way_on 0))) (ahead (is-any (nums-add (nums-gather parts path) (ones (length path)))) 1))
		plain (nums-gather (is-none (any-way (may-open walls))) path))
	(times (if (>= end +make_tunnel) many 0)
		;the longest from each, back from the end: how many go straight on
		;from it that way, each to one that is not the last of all
		(defq on_to (nums-mul (nums-mul goes (ahead is_on 1)) (ahead (nums-mul plain (nums-gather (cells-free) path)) 1)) more 0 long 0
			longs (reverse (map! (lambda (goes_on same way)
				(defq n (if (= goes_on 0) 1 (+ 2 more)) at (+ (!) n -1))
				(setq more (if (= same goes_on 1) (inc more) 0))
				(if (and (>= n +make_tunnel) (/= (elem-get goes at) 0) (/= way (elem-get way_on at))) (progn (setq long (max long n)) n) 0))
			(list on_to on_same way_on) end 0)))
		(when (> long 0)
			(defq from (make-one (filter (# (= (elem-get longs %0) long)) (map! (const !) '() 0 (length longs)))))
			(each! (# (elem-set taken %0 1)) (list path) from (+ from long))
			(push out (list from long))))
	out)

(defun make-item (trick cell world &optional way uses to there)
	; (make-item trick cell world [way uses to there])
	;a thing put on a cell, no other put there after
	(push items (board-item trick cell world way uses to there))
	(elem-set kinds cell trick)
	(elem-set taken cell 1))

(defun tunnel-walls (from long row)
	; (tunnel-walls from long row)
	;a tunnel's walls, in both worlds, once those have theirs: steel but for a
	;wall across its mouth in the one, and in the door out of it in the other;
	;and in it a row of magnets, if it is to have one, now in the world it is
	;gone into in and now in the other, so each switch that has one let go is
	;to the world of the next. There are an odd number, the last let go to
	;the world the door is open in
	(defq run (slice path from (+ from long)) in (make-side) way (way-to w (first run) (second run)) out (way-to w (last run) (elem-get path (+ from long))))
	(each! (lambda (cell)
			(defq mouth (= (!) 1))
			(each (lambda (side)
					(cond
						((= side (way-back way)) (wall-set walls w cell side (if mouth (world-other in) 0)))
						((and (= side way) (/= cell (last run))))
						((and (= side out) (= cell (last run))) (wall-set walls w cell side in))
						((wall-set walls w cell side (const (bit-mask +side_light +side_dark +side_steel))))))
				(make-ways cell)))
		(list run) 1)
	(if row
		(each! (# (make-item +trick_magnet %0 (if (= (% (!) 2) 1) in (world-other in))))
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

(defun walls-over (from most_n least_n goes_on lands)
	; (walls-over from most_n least_n goes_on lands) -> list
	;the (ways-hits) of ways out of cells over a wall that is there, and to
	;stay, in each world, lands one for each: every one twice, and one more if
	;it is of the dark world, in order
	(defq out (nums))
	(each (lambda (stays land world)
			(when (nempty? (defq found (ways-hits from most_n least_n goes_on land)))
				(defq each_one (ones (length found)))
				(setq out (cat out (nums-keep (nums-add (nums-scale found 2) (nums-scale each_one world))
					(nums-gather (nums-gather stays from) (nums-div found (nums-scale each_one +way_hits))))))))
		wall_stays lands '(0 1))
	(sort (as-list out) (const -)))

(defun over-at (from over)
	; (over-at from over) -> (cell way to world)
	;one of (walls-over)
	(defq out (elem-get from (/ over (const (* 2 +way_hits)))) cell (elem-get grid_here out))
	(list cell (elem-get grid_way out) (+ cell (* (% (/ over 2) +way_hits) (elem-get grid_step out))) (if (= (% over 2) 0) +side_light +side_dark)))

(defun make-pits (many)
	; (make-pits many)
	;so many pits off the way through, each next to it if there is a place,
	;so it is rolled by: where nothing on the floor is come to only over it,
	;it is not in the run of a wind, and it is not next to the start or
	;another
	(defq needed (make-needed)
		;is there a way in one world at the least to each from the way through
		by_way (nums-mul (nums-gather on_path grid_there) (nums-mul grid_inside (is-none (nums-div walls (nums-scale grid_one +side_both)))))
		by (any-way by_way))
	(times many
		(defq fit (nums-sub grid_own_one needed))
		(when (defq cell (ifn (make-one (free-of (nums-mul fit by))) (make-one (free-of fit))))
			(make-item +trick_gap cell +side_both)
			(each (# (elem-set needed (cell-by w %0 cell) 1)) (make-ways cell)))))

(defun make-bridge ()
	; (make-bridge)
	;a bridge over the walls of the one world, there and back, one of the
	;longest there is a place for: from a cell to one in line with it,
	;a wall for each of its ramps to go up over, so none is
	;rolled into from behind, both of the same group, and nothing on the floor
	;under it, then or after
	(defq free (nums-gather (cells-free) grid_there) goes_on (nums-mul grid_inside free)
		ways (nums-max (is-num grid_way +go_east) (is-num grid_way +go_south))
		from (ways-from (nums-mul ways (nums-max (first wall_stays) (second wall_stays)))))
	(defq spans (walls-over from +make_span_most +make_span goes_on (map (# (nums-gather %0 grid_back)) wall_stays)))
	(when (nempty? spans)
		(defq steps_of (# (% (/ %0 2) +way_hits)))
		(bind '(cell way to world) (over-at from (elem-get (sort spans (# (- (steps_of %1) (steps_of %0)))) (make-pick (min 6 (length spans))))))
		(defq on (elem-get steps way) n (/ (- to cell) on))
		(make-item +trick_bridge cell world :nil 0 to world)
		(make-item +trick_bridge to world :nil 0 cell world)
		(each (# (elem-set taken (+ cell (* on %0)) 1)) (map! (const !) '() 0 (inc n)))))

(defun make-spring ()
	; (make-spring)
	;a spring, if there is a place for one: by a wall of its own world that is
	;to stay, and over it to a cell in line with it that it may send to, of
	;the same group
	(defq from (ways-from (nums-mul grid_inside (nums-max (first wall_stays) (second wall_stays)))) free (nums-gather (cells-free) grid_there)
		flings (walls-over from +make_fling_most +make_fling grid_inside (list free free)))
	(when (nempty? flings)
		(bind '(cell way to world) (over-at from (make-one flings)))
		(make-item +trick_spring cell world way 0 to world)
		(elem-set taken to 1)))

(defun make-flipper ()
	; (make-flipper)
	;a flipper, if there is a place for one: at the end of a clear run in its
	;own world, nothing on it but pits, one of the longest there are, that it
	;bats the ball along, to a cell it may send to, of the same group
	(defq from (ways-from grid_one) free (nums-gather (cells-free) grid_there)
		clear (nums-gather (is-none (nums-mul taken (is-none (is-num kinds +trick_gap)))) grid_there)
		;of each, by which way and world, and how many steps
		runs (reduce! (lambda (out side world)
			(cond
				((empty? (defq found (ways-hits from +make_bat_most +make_bat (nums-mul clear (is-none (has-side walls side))) free))) out)
				(:t (defq n (nums-mod found (nums-scale (ones (length found)) +way_hits)))
					(cat out (nums-add (nums-scale (nums-sub found n) 2) (nums-add n (nums-scale (ones (length found)) (* world +way_hits))))))))
		(list (list +side_light +side_dark) '(0 1)) (nums)))
	(when (nempty? runs)
		(defq picked (elem-get (sort (sort (as-list runs) (const -)) (# (- (% %1 +way_hits) (% %0 +way_hits)))) (make-pick (min 6 (length runs))))
			out (elem-get from (/ picked (const (* 2 +way_hits)))) cell (elem-get grid_here out) to (+ cell (* (% picked +way_hits) (elem-get grid_step out)))
			world (if (= (% (/ picked +way_hits) 2) 0) +side_light +side_dark))
		(make-item +trick_flipper cell world (elem-get grid_way out) 0 to world)
		(elem-set taken to 1)))

(defun make-furnace (world)
	; (make-furnace world) -> :t | :nil
	;a furnace in a world, if there is a place for one: a stretch of the way
	;through, as long as it may be, with nothing on the floor, that may be
	;rolled along from end to end in that world, and is not on from another.
	;A turn in it takes a ball as long as a cell or more, so with one it is
	;the shorter for it
	(defq hot (path-of +trick_furnace) free (nums-gather (cells-free) path) open (path-open world)
		;how long each stretch of so many is, its turns with it, a cell too
		;long 0 and all under it more, and is it clear
		clear (nums-mul (nums-mul free open) (ahead free 1)) left (nums-scale (ones (length path)) (- (inc +make_hot) 2)) fits (list (cat clear)))
	(each (lambda (long)
			(setq clear (nums-mul clear (nums-mul (ahead open (- long 2)) (ahead free (dec long))))
				left (nums-sub (nums-sub left (ones (length path))) (ahead on_turn (- long 2))))
			(push fits (nums-mul clear (is-any (nums-max left (slice grid_none 0 (length path)))))))
		'(3 4 5))
	(some (lambda (long)
			(when (defq from (make-one (nums-keep (slice grid_own 0 (length path)) (nums-mul (elem-get fits (- long 2)) (not-beside hot long)))))
				(each! (# (make-item +trick_furnace %0 world)) (list path) from (+ from long))
				:t))
		'(5 4 3 2)))

(defun make-walled (cells_in way world)
	; (make-walled cells_in way world)
	;a wall put down each side of a passage in a world, where it has none
	(each (lambda (cell)
			(each (# (defq val (wall-at walls cell %0)) (unless (bits? val world) (wall-set walls w cell %0 (logior val world))))
				(list (way-right way) (way-left way))))
		cells_in))

(defun make-past? (cell way)
	; (make-past? cell way) -> :t | :nil
	;may what ends a try be put next to a cell that way: with nothing on the
	;floor there, and off the way through
	(and (find way (make-ways cell)) (= (elem-get taken (defq to (cell-by w way cell))) 0) (not (find to path))
		(= 0 (logand (wall-at walls cell way) (const (logior +side_steel +side_opens))))))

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
	(bind '(runs &ignore) (path-straights world))
	(defq leans (path-of +trick_slope) count (slice grid_own 0 (length path))
		;to each side, may what ends a try be put by the first cell, and by
		;those after it
		sides (map (# (list (path-past way_on %0) (path-past way_in %0))) '(1 3)))
	(some (lambda (long)
			(defq fit (nums-mul (elem-get runs (- long 2)) (not-beside leans long)))
			(when (> (defq many (nums-sum fit)) 0)
				;each twice, once for the low side to the right and once to the
				;left, those with such a place first
				(defq by (reduce! (lambda (out (at_first later) side)
						(cat out (nums-keep (nums-add (nums-scale count 2) (nums-scale (ones (length path)) side))
							(nums-mul fit (reduce! (# (nums-max %0 (ahead later %1))) '((1 2 3)) at_first 0 (dec long))))))
					(list sides '(0 1)) (nums))
					picked (if (nempty? by) (make-one (sort (as-list by) (const -)))
						(+ (* 2 (elem-get (nums-keep count fit) (/ (defq at (make-pick (* 2 many))) 2))) (% at 2)))
					from (/ picked 2) cells_in (slice path from (+ from long)) way (elem-get way_on from)
					low (logand (+ way (if (= (% picked 2) 0) 1 3)) (const (dec +ways))) by (filter (# (make-past? %0 low)) cells_in))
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
	(bind '(runs go_on) (path-straights world))
	(defq free (nums-gather (cells-free) path) past (path-past way_in 0) all (nums) deep (nums))
	(each (lambda (long)
			(defq fit (nums-mul (nums-mul (elem-get runs (- long 2)) (ahead go_on (dec long))) (nums-mul (ahead on_turn long) (ahead free long)))
				each_one (nums-add (nums-scale (slice grid_own 0 (length path)) +ways) (nums-scale (ones (length path)) long)))
			(setq all (cat all (nums-keep each_one fit)) deep (cat deep (nums-keep each_one (nums-mul fit (ahead past long))))))
		'(3 2))
	(when (defq picked (ifn (make-one deep) (make-one all)))
		(defq from (/ picked +ways) long (% picked +ways) way (elem-get way_on from) cells_in (slice path from (+ from long)) foot (elem-get path (+ from long)))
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
	(defq open (path-open world) calm (nums-max (nums-gather (cells-free) path) (nums-gather trick_gives (nums-gather kinds path)))
		walled (# (has-side (path-walls way_in %0) world))
		fit (nums-mul (nums-mul (nums-mul open (ahead (nums-mul open on_same) 1)) (ahead (nums-gather (cells-free) path) 1)) (nums-mul calm (ahead calm 2))))
	(if (/= trick +trick_laser) (setq fit (nums-mul fit (ahead (nums-mul (walled 1) (walled 3)) 1))))
	(when (defq at (make-one (nums-keep (slice grid_own 0 (length path)) fit)))
		(defq from (elem-get path at) cell (elem-get path (inc at)) to (elem-get path (+ at 2)) way (elem-get way_on at))
		;the way its passage goes, down the board or across
		(make-item trick cell world (if (or (= way +go_north) (= way +go_south)) +go_north +go_east))
		(elem-set taken from 1)
		(elem-set taken to 1)
		:t))

(defun lock-jump (at)
	; (lock-jump at) -> :nil | lock
	;now and then, a wall across the way that only a jump goes past
	(when (and (> jumps 0) (= (make-pick 3) 0))
		(wall-set walls w (elem-get path at) (way-to w (elem-get path at) (elem-get path (inc at))) +side_both)
		(list +trick_jump)))

(defun lock-gap (at)
	; (lock-gap at) -> :nil | lock
	;a gap, near there, where the way runs straight and nothing turns off it:
	;as likely as not a wind before it throws the ball over, in the one
	;world, and if not speed is wanted, and nothing is before it
	(when (defq gap (some! (lambda ()
				(defq k (!) cell (elem-get path k) way (way-to w (elem-get path (dec k)) cell))
				(and (= (length (make-open cell)) 2) (some! (# (= (elem-get taken %0) 0)) (list path) :t (- k 2) (+ k 2))
					(= way (way-to w (elem-get path (- k 2)) (elem-get path (dec k))) (way-to w cell (elem-get path (inc k)))) k))
			'() :nil (max 2 (- at 2)) (min (+ at 3) (dec (length path)))))
		(make-item +trick_gap (elem-get path gap) +side_both)
		(elem-set taken (elem-get path (inc gap)) 1)
		(defq run (elem-get path (dec gap)) throw (and (= (elem-get taken run) 0) (= (make-pick 2) 0)))
		(if throw (make-item +trick_wind run (make-side) (way-to w run (elem-get path gap))) (elem-set taken run 1))
		(list (if throw +trick_wind +trick_speed))))

(defun lock-weak (at)
	; (lock-weak at) -> lock
	;a weak wall
	(defq cell (elem-get path at))
	(wall-set walls w cell (way-to w cell (elem-get path (inc at))) (const (bit-mask +side_light +side_dark +side_weak)))
	(list +trick_heavy))

(defun lock-gate (at)
	; (lock-gate at) -> lock
	;a gate, and which it is, of those there are so far
	(defq cell (elem-get path at) which gated)
	(wall-set walls w cell (way-to w cell (elem-get path (inc at))) (wall-gate which))
	(setq gated (inc gated))
	(list +trick_key which))

(defun make-key (which part)
	; (make-key which part)
	;the key of a gate, in one world or the other, somewhere before it: where
	;the way to it comes last, or, on a big board, anywhere before that and
	;one of those furthest from it
	(defq gated_by (is-num walls (wall-gate which))
		gate (first (nums-keep order (nums-gather (nums-max (way-of gated_by +go_north) (way-of gated_by +go_west)) order)))
		from (if (>= w +make_far) (make-pick (inc part)) part)
		off (cells-off gate)
		cells_in (as-list (free-of (is-num parts from))))
	(if (>= w +make_far) (setq cells_in (sort cells_in (# (- (elem-get off %1) (elem-get off %0)))) cells_in (slice cells_in 0 (min +make_furthest (length cells_in)))))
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
							(some (# (and (= (elem-get %0 +item_cell) to) (item-is? %0 +trait_ends) (bits? (elem-get %0 +item_world) world))) items))
						(wall-set walls w cell way (logand val (logxor +side_both world)))
						:t))))
		items)))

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
	; (make-path least long_most cover) -> nums
	;a way from the start to the hole, laid before there is a maze round it:
	;a line, and then a stretch of it that runs straight put out to a side,
	;time and again. First each goes as far as a part of the board the way is
	;not in yet, till it is in as many as is asked, and then any will do, till
	;it is of a length picked from the shorter half of those it may be
	(defq path (reduce (const push) (make-line start hole) (nums)) used (cat grid_none) want (+ least (make-pick (inc (/ (- long_most least) 2)))) tries 0
		;how many of it are in each part of the board, and which that is in
		;a bit each
		counts (fill (cap 9 (nums)) 9 0) been 0 wide (/ (+ w 2) 3)
		put (lambda (cell)
			(elem-set used cell 1)
			(defq part (cell-part w cell) n (inc (elem-get counts part)))
			(elem-set counts part n)
			(if (= n 1) (setq been (+ been (<< 1 part)))))
		take (lambda (cell)
			(elem-set used cell 0)
			(defq part (cell-part w cell) n (dec (elem-get counts part)))
			(elem-set counts part n)
			(if (= n 0) (setq been (- been (<< 1 part))))))
	(each put path)
	(while (and (< (++ tries) +make_bulges) (or (defq short (< (bitcnt been) cover)) (< (dec (length path)) want)))
		(defq i (make-pick (dec (length path))) step (- (elem-get path (inc i)) (elem-get path i)) way (elem-get grid_by_step (+ step w)) n 1 long (inc (make-pick +make_run))
			side (if (= (make-pick 2) 0) (way-right way) (way-left way)))
		(while (and (< n long) (< (+ i n 1) (length path)) (= step (- (elem-get path (+ i n 1)) (elem-get path (+ i n))))) (++ n))
		;how far out it can go, all of it, and is to
		(defq run (slice path i (+ i n 1)) outs (list) far (min (if short (* 2 wide) (inc (make-pick +make_out))) (/ (- long_most (dec (length path))) 2)) there :nil out_by (elem-get steps side))
		(while (and (> far 0) (not there) (every (# (and (/= (elem-get grid_inside (+ (* %0 +ways) side)) 0) (= (elem-get used (+ %0 out_by)) 0))) run))
			(setq far (dec far) run (nums-add run (nums-scale (ones (length run)) out_by)) there (and short (/= (logior been (way-been run)) been)))
			(push outs run))
		(when (and (nempty? outs) (or there (not short)))
			(defq lefts (reduce (# (push %0 (first %1))) outs (nums)) rights (reverse (reduce (# (push %0 (last %1))) outs (nums))))
			(each! take (list path) (inc i) (+ i n))
			(setq run (slice run 1 -2) path (cat (slice path 0 (inc i)) lefts run rights (slice path (+ i n) -1)))
			(each (# (each put %0)) (list lefts run rights))))
	path)

(defun make-grown (path)
	; (make-grown path) -> walls
	;a maze round a way through, one way and no more between any two of its
	;cells: from any of those there are a branch is grown, a few cells long,
	;straight on as likely as not, till no cell is left
	(defq walls (maze-walls (maze-grown (nums-mul grid_step grid_inside) (cat grid_none) path +make_branch rnd)))
	(each! (lambda (from to) (wall-set walls w from (way-to w from to) 0)) (list (most path) (rest path)))
	walls)

(defun board-open? (board &optional groups)
	; (board-open? board [groups]) -> :t | :nil
	;may there be a way to the hole, were every gate open, every power had
	;and the switches without end: by the walls of the two worlds and what
	;ends a try alone. If not, (board-solve) would find none either, and
	;would be long about it. With groups, a number for each cell, below 0
	;none, as if all of a group, that are side by side, could be come to in a
	;world from any of it there: so of a board that is not done, whose
	;bridges and the like, that join only those of a group, are yet to come,
	;there is no way if this says there is none
	(enum-bind +board board w h start hole walls items)
	(bind '(grid_step grid_here grid_there grid_inside grid_one &ignore) (board-grid w h))
	(defq cells (* w h) on (board-on board) twos (nums-scale grid_one 2)
		;may each wall be gone through, and is each step within a group
		opens (nums-min (nums-add (nums-mod (nums-div walls (nums-scale grid_one +side_weak)) twos) (nums-div walls (nums-scale grid_one +side_gate_a))) grid_one)
		within (if groups (progn (defq mine (nums-gather groups grid_here))
				(nums-mul (nums-mul grid_inside (nums-sub grid_one (nums-min (nums-abs (nums-sub mine (nums-gather groups grid_there))) grid_one)))
					(nums-min (nums-max (nums-add mine grid_one) (nums-sub grid_one grid_one)) grid_one)))
			(nums-sub grid_one grid_one))
		shut (nums-sub grid_one opens)
		adds (apply (const cat) (map (# (nums-mul grid_step (nums-max within (nums-sub grid_one (nums-mul %0 shut)))))
			(list (nums-mod walls twos) (nums-mod (nums-div walls twos) twos)))))
	(each (lambda (to) (times cells (push adds to))) (list cells (neg cells)))
	;the node a ball ends at that comes to a cell in a world, :nil none
	(defq node (lambda (cell world) (if (= world +side_dark) (+ cell cells) cell))
		come (lambda (cell world)
			(cond
				((not (defq item (item-at on cell world))) (node cell world))
				((item-is? item +trait_ends) :nil)
				((item-is? item +trait_sends) (node (elem-get item +item_to) (elem-get item +item_there)))
				((node cell world)))))
	(each (lambda (item)
			(defq cell (elem-get item +item_cell))
			(when (or (= (first item) +trick_gap) (item-is? item (const (bit-mask +trait_ends +trait_sends))))
				(each (lambda (world)
						(when (bits? (elem-get item +item_world) world)
							(each! (lambda (step)
									(defq way (!) from (- cell step) at (+ (* (node from world) +ways) way))
									(and (<= 0 from) (< from cells) (/= (elem-get adds at) 0) (= (elem-get within (+ (* from +ways) way)) 0)
										(elem-set adds at
											;over a pit, but not into it if a wall is past it
											(if (defq to (if (= (first item) +trick_gap)
													(if (= 0 (logand (wall-at walls cell way) world)) (come (+ cell step) world))
													(come cell world)))
												(- to (node from world)) 0))))
								(list (way-steps w)))
							;what would end a try is asleep as its world comes
							(if (item-is? item +trait_sends)
								(elem-set adds (+ (* cells +worlds +ways) (node cell (world-other world))) (- (come cell world) (node cell (world-other world)))))))
					(list +side_light +side_dark))))
		items)
	;no further than the hole
	(each (# (elem-set adds (* (+ hole %0) +ways) +flood_each)) (list 0 cells))
	(defq flood (flood-from (flood adds (* cells +worlds)) (node start (elem-get board +board_world))))
	(< (flood-go flood) (flood-count flood)))

(defun make-passed (&optional groups)
	; (make-passed [groups]) -> :t | :nil
	;may there be a way through, (board-open?), those of what ends a try on
	;the way that shut it taken off if they alone do: all are, and then each
	;that leaves a way is put back
	(defq open? (lambda (seq) (board-open? (list w h start hole walls seq switches world_in) groups)) ends (list) kept (list))
	(or (open? items) (progn
		(each (# (push (if (and (or (= (first %0) +trick_trap) (= (first %0) +trick_enemy)) (/= (elem-get on_path (elem-get %0 +item_cell)) 0)) ends kept) %0)) items)
		(when (and (nempty? ends) (open? kept))
			(each (# (unless (open? (push kept %0))
					(pop kept)
					(elem-set taken (elem-get %0 +item_cell) 0)
					(elem-set kinds (elem-get %0 +item_cell) 0))) ends)
			(setq items kept)
			:t))))

(defun board-try (plan rnd start hole world_in)
	; (board-try plan rnd start hole world_in) -> :nil | (board doors)
	;a likely level, of a +plan and a seed, from that cell to that, begun in
	;that world, :nil if the way there is not one that will do, or there was
	;no room for even one of the tunnels it is to have, and the cells those
	;are left from
	(bind '(w locks gates deadlies jumps opened cuts uses switches way cover tunnels glues tubes bridges pits magnets rows springs flippers crushers lasers furnaces slopes chutes &ignore) plan)
	(defq h w cells (* w h) gated 0 locks (+ locks gates) walls :nil order :nil before :nil
		items (list) taken (cat grid_none) kinds (cat grid_none) path (list))
	;the way through, no longer than will do, the switches and what is gone
	;round to come, nor so short or too near for its locks, and then a maze
	;round it
	(defq most (/ (* way 3) 4) least (min (dec most) (max locks (make-least plan))) path (make-path least most cover))
	(when (and (<= least (dec (length path)) most) (>= (bitcnt (way-been path)) cover))
	(setq walls (make-grown path))
	(bind '(order before) (make-order))
	(bind '(way_on way_in is_on on_same on_turn) (path-table))
	;is each cell on the way through, and every way out of each, in that order
	(defq on_path (reduce (# (elem-set %0 %1 1)) path (cat grid_none))
		order_ways (nums-add (nums-scale (nums-gather order grid_here) +ways) grid_way))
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
	(defq doors (filter (# (= (wall-at walls (elem-get path %0) (way-to w (elem-get path %0) (elem-get path (inc %0)))) 0))
			(map! (# (* (inc (!)) +make_room)) '() 0 (/ (- (length path) 2) +make_room)))
		hang (lambda (val) (each (# (wall-set walls w (elem-get path %0) (way-to w (elem-get path %0) (elem-get path (inc %0))) val)) doors)))
	(hang +side_both)
	(bind '(rooms count_rooms) (make-parts))
	(hang 0)
	(defq bored (make-tunnels tunnels)
		;how far along the way through what a cell is on turns off it, and
		;are two of a room, and both before each tunnel or both after it, so
		;that to be sent from one to the other goes by none
		;from each the one before it, till all are at one on the way, twice as
		;many at a time
		alongs (nums-gather (reduce! (# (elem-set %0 %1 (!))) (list path) (cat grid_none)) (progn
			(defq from (nums-add (nums-mul grid_own on_path) (nums-mul before (is-none on_path))) far 1)
			(while (< far cells) (setq from (nums-gather from from) far (* far 2)))
			from))
		;a number for each cell, the same for those that are joined so, -1 one
		;of a tunnel, that is with none
		groups (nums-scale rooms (inc (length bored))) in_one grid_none
		from_on (# (nums-min (nums-max (nums-sub alongs (nums-scale grid_own_one (dec %0))) grid_none) grid_own_one)))
	(each (lambda ((from long))
			(defq past (from_on (+ from long)))
			(setq groups (nums-add groups past) in_one (nums-add in_one (nums-sub (from_on from) past))))
		bored)
	(setq groups (nums-sub (nums-mul groups (nums-sub grid_own_one in_one)) in_one))
	;those joined to a cell, itself with them, none if it is with none
	(defq joined-to (# (if (= (defq group (elem-get groups %0)) -1) grid_none (is-num groups group))))
	(each (lambda ((want &optional which))
			(defq k (!) cells_in (free-of (is-num parts k))
				world (if (= (make-pick 4) 0) +side_light +side_dark))
			(if which (make-key which k))
			(and (not which) (/= want +trick_wind) (defq cell (ifn (make-one (free-of (nums-mul (is-num parts k) (dead-ends)))) (make-one cells_in)))
				(if (= want +trick_jump)
					;into the next part, in either world
					(when (defq to (make-one (free-of (is-num parts (inc k)))))
						(make-jump cell world to))
					(make-item want cell world :nil (inc (make-pick uses))))))
		locked)
	;what ends a try, on the way through, now in one world and now the other
	(defq world (make-side))
	(each! (lambda ()
			(when (defq cell (make-one (make-free (slice path (/ (* (!) (length path)) deadlies) (/ (* (inc (!)) (length path)) deadlies)))))
				(make-item (if (= (make-pick 2) 0) +trick_trap +trick_enemy) cell world)
				(setq world (world-other world))))
		'() 0 deadlies)
	;magnets, on the way through, now in one world and now the other, so it
	;is to be come to in the one they are not in, or left by it
	(times magnets
		(when (defq cell (make-one (make-free path)))
			(make-item +trick_magnet cell world)
			(setq world (world-other world))))
	;winds along the way through, one for each lock and one more, but where
	;the two worlds are the same
	(times (if (> cuts 0) (inc locks) 0)
		(defq i (make-pick (dec (length path))) at (elem-get path i))
		(and (= (elem-get taken at) 0) (/= (elem-get parts at) -1)
			(make-item +trick_wind at (make-side) (way-to w at (elem-get path (inc i))))))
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
				(defq side (make-side) to (make-one (free-of (nums-mul (joined-to cell) (is-none (is-num grid_own cell))))))
				(if (and to (= (make-pick 2) 0))
					(make-jump cell side to)
					(make-item +trick_jump cell side :nil 0 cell (world-other side)))))
		'() 0 jumps)
	;tunnels, each to one of the cells furthest over the board from it that
	;are in its own part, and not next to it
	(times tubes
		(when (defq cell (make-one (make-free order)))
			(defq off (cells-off cell)
				ends (sort (filter (# (> (elem-get off %0) 2)) (free-of (joined-to cell))) (# (- (elem-get off %1) (elem-get off %0)))))
			(if (nempty? ends) (make-tube cell (make-side) (elem-get ends (make-pick (min 3 (length ends))))))))
	;switches that run out have more to be had in every part, in each world
	(when (> switches 0)
		(each! (lambda ()
				(defq part (!))
				(each (lambda (world)
						(if (defq cell (make-one (free-of (is-num parts part))))
							(make-item +trick_fill cell world)))
					(list +side_light +side_dark)))
			'() 0 count_parts)
		(if (defq cell (make-one (make-free order))) (make-item +trick_drain cell +side_light)))
	(when (> cuts 0) (make-worlds) (each! (# (tunnel-walls (first %0) (second %0) (< (!) rows))) (list bored)))
	(make-winds)
	;no more laid on one there can be no way through whatever is, as what is
	;still to come is the most of the work. Those of a group may be joined yet
	(when (make-passed groups)
	;a help to be earned, off the way through, at a dead end if there is one,
	;where the two worlds are not the same
	(when (> cuts 0)
		(defq off (nums-mul (is-any (nums-add parts grid_own_one)) (is-none on_path)) cell (ifn (make-one (free-of (nums-mul off (dead-ends)))) (make-one (free-of off))))
		(if cell (make-item +trick_help cell (make-side))))
	(defq world (make-side))
	;chutes, as they are the hardest to find a place for, then crushers and
	;lasers by turns, and slopes, each now in the one world and now in the
	;other, and then pits, bridges, springs, flippers and furnaces, once the
	;walls are as they will be
	(defq leant (lambda (made many)
		(times many
			(or (made world) (made (world-other world)))
			(setq world (world-other world)))))
	(leant (const make-chute) chutes)
	(each! (lambda ()
			(defq turn (!))
			(each (# (when (< turn %1)
					(or (make-timed %0 world) (make-timed %0 (world-other world)))
					(setq world (world-other world))))
				(list +trick_crusher +trick_laser) (list crushers lasers)))
		'() 0 (max crushers lasers))
	(leant (const make-slope) slopes)
	(make-pits pits)
	;is each a wall that is there to stay in the one world, and in the other
	(defq wall_stays (map (# (nums-mul (has-side walls %0) (is-none (may-open walls)))) (list +side_light +side_dark)))
	(times bridges (make-bridge))
	(times springs (make-spring))
	(times flippers (make-flipper))
	(times furnaces (or (make-furnace (make-side)) (make-furnace +side_light) (make-furnace +side_dark)))
	(and (or (= tunnels 0) (nempty? bored)) (make-passed) (list (list w h start hole walls items switches world_in)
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
	(or (= (elem-get board +board_flips) 0) (first (board-solve board (board-start board (world-other (elem-get board +board_world)))))))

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
			(and (first solved) (fits one (first solved)) (other-too? one) (list one solved (- (length (first solved)) (route-rolls (first solved)))))))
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
	(defq plan (board-plan grade index) cell_ways (ways-all (first plan) (first plan)) steps (way-steps (first plan)) may_stick (elem-get plan +plan_stuck) way (elem-get plan +plan_way) both (> (elem-get plan +plan_cuts) 0) tries 0 goods 0 enough (max +make_goods_least (- +make_goods grade)) doors '() out_doors '() out :nil other :nil most 0 furthest 0
		;does a way through go by one of the tunnels a level has, if any
		fits (lambda (board route)
			(or (empty? doors) (some (# (find %0 (route-cells board route))) doors))))
	(bind '(grid_step grid_here grid_there grid_inside grid_one grid_way grid_next grid_back grid_count grid_none grid_own_one grid_own grid_by_step) (board-grid (first plan) (first plan)))
	;a row of magnets in one level and not the next, but in the last
	(and (/= index (dec +board_levels)) (= (% (+ seed index) 2) 0) (setq plan (elem-set (cat plan) +plan_rows 0)))
	(while (and (< goods enough) (< tries +make_tries))
		;the other tasks of the node have a turn between them
		(task-slice)
		(defq tried (board-try plan (rnd-hash seed (+ (* grade +board_levels) index) (++ tries)) start hole world) board (if tried (first tried)) doors (if tried (second tried)) solved (if board (board-solve board (board-start board)) '(:nil 0 0 0))
			route (elem-get solved +solved_route) against (elem-get solved +solved_against))
		;a ball that goes against the arrows on the way looks to be a fault
		(when (and route (= against 0)
				(fits board route)
				;where the two are the same, either will do
				(or (not both) (not (elem-get (board-solve board (board-start board) +seek_alone) +solved_route)))
				;the longest to tell, so the last
				(or may_stick (= (elem-get (board-solve board (board-start board) +seek_all) +solved_stuck) 0)))
			(defq long (length route) rolls (route-rolls route) switched (- long rolls)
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
				;the furthest across the board first
				off (sort (filter (# (/= %0 from)) (map! (const !) '() 0 cells)) (# (- (apart %1) (apart %0)))))
			(setq start (elem-get off (pick (/ cells +make_across) 102)))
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
(export-symbols '(trick_gives route-cover *board_grades* *board_first* *make_locks* +board_levels board-plan board-looks stack-plan board-open? board-level board-stack make-least route-rolls))
(env-pop)
