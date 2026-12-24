;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the levels of a stack of Worlds, ./board.inc, made of the stack's name,
; the same for anyone given it, each proved to have a way through by
; ./solve.inc before it is given
;
; A maze with one way between any two cells is made, and its hole put at the
; far end of it. Locks are put along the way there, a gap or a weak wall,
; each with its power somewhere before it, or a wall that only a jump
; somewhere before it goes past, or a gate, its key somewhere before it, on a
; big board far off; then what is in one world only,
; so that the way through must go from one to the other: what ends a try
; now in the light and now in the dark, and a wind against the run at a gap
; in the world its power is taken in.
;
; That maze is one world's. The other's is another, of the same cells
; between the same locks, (make-other), and what keeps a lock from being
; gone round, the walls between what is before it and after, is of steel,
; in both. Then the way through each world is cut by walls of its own.
;
; That is only a likely level. One will do if it has a way through, if it
; can not be done in one world, and, but for the last of a stack, if there
; is nowhere in it to be stuck; and of the first few that will do, the one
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
;how many tunnels under the floor, and may the ball be stuck in it
(enums +plan 0
	(enum span locks gates deadlies jumps opened cuts uses flips way cover tunnels glues tubes stuck))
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
		((7 0 0 1 0 1 1 1 0 20 5 0 0 0 :nil) (7 2 1 4 1 2 3 1 0 32 6 1 1 1 :t))
		((9 0 1 2 0 1 1 1 0 28 6 1 0 1 :nil) (9 1 2 6 2 2 4 2 0 48 7 1 2 1 :t))
		((11 1 1 3 0 2 2 1 0 40 7 1 1 1 :nil) (11 2 2 8 2 3 5 2 0 70 8 2 3 2 :t))
		((13 1 1 4 1 2 2 1 0 60 8 1 2 1 :nil) (13 2 2 10 3 4 6 2 0 100 9 3 4 2 :t))
		((15 1 1 5 1 3 2 1 0 90 9 2 2 1 :nil) (15 2 3 12 3 5 7 2 0 140 9 4 5 3 :t)))
	;the first level of all, of a player who has cleared none: its two
	;worlds are the same, (board-alike?), so a switch seems to do nothing
	*board_first* '(7 0 0 0 0 1 0 1 0 26 6 0 0 0 :nil)
	;how many levels a stack is, the first the ball may be stuck in, whose
	;switches run out, and how many more it has than what ends a try
	+board_levels 10 +board_hard 6 +board_spare 1
	;how many levels that will do are made for one, and the most made in all
	+make_goods 6 +make_tries 600
	;the fewest switches one whose switches run out starts with
	+make_fewest 2
	;one level in so many has its hole as near its start as there is one with
	;a long way to it, the rest as far across the board
	+make_tease 3
	;the least span whose keys may be before an earlier lock than the one
	;before their gate, and are of the furthest from it, so many to pick of
	+make_far 11 +make_furthest 6
	;how many cells of the way through are in a room, all walls round it but
	;for a door to the next, so a switch is no way by any of them
	+make_room 8
	;how many mazes are made for one with a way that goes over enough
	+make_mazes 20
	;the fewest cells of a tunnel, the one it is gone into from too
	+make_tunnel 4)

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

(defun route-walk (board route)
	; (route-walk board route) -> (num world cells)
	;how many of the nine parts of a board, (cell-part), a way through goes
	;over, the world it ends in, and the cells it goes to
	(defq w (first board) cell (elem-get board +board_start) world (elem-get board +board_world) on (board-on board) been 0 cells (list)
		here (lambda () (push cells cell) (setq been (logior been (<< 1 (cell-part w cell))))))
	(here)
	(each (lambda (step)
			(if (= step +go_flip) (setq world (logxor world +side_both))
				(setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (= (first item) +trick_gap) (setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (item-sends? item) (bits? (elem-get item +item_world) world)
				(setq cell (elem-get item +item_to) world (elem-get item +item_there)))
			(here))
		route)
	(list (count-bits been) world cells))

(defun route-cover (board route)
	; (route-cover board route) -> num
	(first (route-walk board route)))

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

(defun make-ways (cell)
	; (make-ways cell) -> (way ...)
	;the ways from a cell that stay on the board
	(defq x (% cell w) y (/ cell w))
	(filter (lambda (way)
			(case way (+go_north (> y 0)) (+go_east (< x (dec w))) (+go_south (< y (dec h))) (:t (> x 0))))
		(list +go_north +go_east +go_south +go_west)))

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
	(some (# (if (= (cell-by w %0 from) to) %0)) (list +go_north +go_east +go_south +go_west)))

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

(defun tunnel-walls (from long)
	; (tunnel-walls from long)
	;a tunnel's walls, in both worlds, once those have theirs: steel but for a
	;wall across its mouth in the one, and in the door out of it in the other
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
		(list run) 1))

(defun make-item (trick cell world &optional way uses to there)
	; (make-item trick cell world [way uses to there])
	;a thing put on a cell, no other put there after
	(push items (board-item trick cell world way uses to there))
	(elem-set taken cell 1))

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
							(some (lambda ((trick cell there &ignore)) (and (= cell to) (<= +trick_deadly_first trick +trick_deadly_last) (bits? there world))) items))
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

(defun board-try (plan rnd start world_in)
	; (board-try plan rnd start world_in) -> :nil | (board doors)
	;a likely level, of a +plan and a seed, from that cell in that world,
	;:nil if there was no room for even one of the tunnels it is to have,
	;and the cells those are left from
	(bind '(w locks gates deadlies jumps opened cuts uses switches way cover tunnels glues tubes &ignore) plan)
	(defq h w cells (* w h) gated 0 locks (+ locks gates) walls :nil been :nil
		items (list) taken (fill (cap cells (nums)) cells 0) path (list))
	;the hole, one of those furthest across the board from the start, or now
	;and then nearest, that are no longer a way off than will do, the switches
	;and what is gone round to come, nor so short or too near for its locks,
	;and the way to which goes over as much of the board as is asked, of a
	;maze that has one, or of the last made if none has
	(defq order :nil before :nil near (list) far (list) again +make_mazes most (/ (* way 3) 4) least (min (dec most) (max locks (dec (make-least plan))))
		sign (if (= (make-pick +make_tease) 0) -1 1)
		apart (# (+ (abs (- (% %0 w) (% start w))) (abs (- (/ %0 w) (/ start w))))))
	(while (and (empty? near) (> again 0))
		(-- again)
		(setq walls (make-all +side_both) been (fill (cap cells (nums)) cells 0))
		(make-maze walls start (const (lambda (&ignore) :t)))
		(bind '(maze_order maze_before) (make-flood start '()))
		;how far off each cell is, and which of the parts the way to it is over
		(defq deep (fill (cap cells (nums)) cells 0) over (fill (cap cells (nums)) cells 0))
		(each (lambda (cell)
				(defq from (elem-get maze_before cell))
				(if (/= cell start) (elem-set deep cell (inc (elem-get deep from))))
				(elem-set over cell (logior (elem-get over from) (<< 1 (cell-part w cell)))))
			maze_order)
		(setq order maze_order before maze_before far (filter (# (< least (elem-get deep %0) most)) order)
			near (filter (# (>= (count-bits (elem-get over %0)) cover)) far)))
	(if (empty? near) (setq near (if (empty? far) (list (last order)) far)))
	(setq near (sort near (# (* sign (- (apart %1) (apart %0))))))
	(defq hole (elem-get near (make-pick (min 4 (length near)))) cell hole)
	(while (/= cell start)
		(push path cell)
		(setq cell (elem-get before cell)))
	(push path start)
	(setq path (reverse path))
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
		along (lambda (cell)
			(until (defq at (find cell path)) (setq cell (elem-get before cell)))
			at)
		joined (lambda (cell to)
			(and (= (elem-get rooms to) (elem-get rooms cell))
				(or (empty? bored) (progn (defq a (along cell) b (along to))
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
	(when (> cuts 0) (make-worlds) (each (# (apply (const tunnel-walls) %0)) bored))
	(make-winds)
	;a help to be earned, off the way through, at a dead end if there is one,
	;where the two worlds are not the same
	(when (> cuts 0)
		(defq off (make-free (filter (# (and (/= (elem-get parts %0) -1) (not (find %0 path)))) order))
			cell (ifn (make-one (filter (# (= (length (make-open %0)) 1)) off)) (make-one off)))
		(if cell (make-item +trick_help cell (make-side))))
	(if (or (= tunnels 0) (nempty? bored)) (list (list w h start hole walls items switches world_in)
		(map (lambda ((from long)) (elem-get path (+ from long -1))) bored))))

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

(defun make-tight (made way)
	; (make-tight made way) -> made
	;a level whose switches run out made to start with too few to get through
	;it, so a pad that fills them must be gone for: one more than the fewest
	;there is a way with of no more steps than that, or the fewest if that
	;one would do without; as it was if it can't be so. It is to have a way
	;from either world, as the ball may drop to it in either
	(defq board (first made) play (board-start board) flips (elem-get board +board_flips) n +make_fewest least :nil
		bare (filter (# (/= (first %0) +trick_fill)) (elem-get board +board_items))
		;a try at so many, :nil if no way, and is it with none to be had
		with (lambda (n items) (task-slice)
			(defq one (elem-set (elem-set (cat board) +board_flips n) +board_items items) solved (board-solve one (elem-set (cat play) +play_flips n)))
			(and (first solved) (other-too? one) (list one solved (length (filter (# (= %0 +go_flip)) (first solved)))))))
	(while (and (not least) (< n flips))
		(and (defq one (with n (elem-get board +board_items))) (<= (length (first (second one))) way) (setq least n))
		(++ n))
	(defq tight (cond
		((not least) :nil)
		((not (with (inc least) bare)) (with (inc least) (elem-get board +board_items)))
		((not (with least bare)) (with least (elem-get board +board_items)))))
	(if (and tight (= (elem-get (elem-get tight +made_solved) +solved_against) 0)) tight made))

(defun board-make (seed grade index start world)
	; (board-make seed grade index start world) -> made
	;a level of a stack, a +made, begun at that cell in that world: of the first few
	;likely ones that will do, the one whose way through switches the most,
	;and then is the longest; and if none is as long and as short as was
	;asked, the one that rolls the furthest
	(defq plan (board-plan grade index) may_stick (elem-get plan +plan_stuck) way (elem-get plan +plan_way) both (> (elem-get plan +plan_cuts) 0) tries 0 goods 0 out :nil other :nil most 0 furthest 0)
	(while (and (< goods +make_goods) (< tries +make_tries))
		;the other tasks of the node have a turn between them
		(task-slice)
		(defq tried (board-try plan (rnd-hash seed (+ (* grade +board_levels) index) (++ tries)) start world) board (if tried (first tried)) solved (if board (board-solve board (board-start board) (if may_stick 0 +seek_all)) '(:nil 0 0 0))
			route (elem-get solved +solved_route) stuck (elem-get solved +solved_stuck) against (elem-get solved +solved_against))
		;a ball that goes against the arrows on the way looks to be a fault
		(when (and route (= against 0) (or may_stick (= stuck 0))
				;by one of its tunnels, if it has any
				(or (empty? (second tried)) (progn (defq been (third (route-walk board route))) (some (# (find %0 been)) (second tried))))
				;where the two are the same, either will do
				(or (not both) (not (elem-get (board-solve board (board-start board) +seek_alone) +solved_route))))
			(defq switched (length (filter (# (= %0 +go_flip)) route)) long (length route) rolls (- long switched)
				;switches first, then how long, less than a hundred
				worth (+ (* switched 100) long))
			(cond
				((and (<= long way) (>= rolls (make-least plan)) (>= (route-cover board route) (elem-get plan +plan_cover)) (other-too? board))
					(++ goods)
					(if (> worth most) (setq most worth out (list board solved switched))))
				((> rolls furthest)
					(setq furthest rolls other (list board solved switched))))))
	(and out (> (elem-get plan +plan_flips) 0) (setq out (make-tight out way)))
	(ifn (ifn out other) (throw "No level will do !" (list seed grade index))))

(defun board-level (name grade index start &optional world)
	; (board-level name grade index start [world]) -> made
	;a level of the stack of a name, for a player of a grade, that cell its
	;start, the hole of the one before, or -1 for the first, and the world
	;the way through that one ends in, the light if not said
	(defq seed (rnd-name-seed name) span (elem-get (board-plan grade 0) +plan_span))
	(board-make seed grade index (if (= start -1) (% seed (* span span)) start) (ifn world +side_light)))

(defun made-ends (made)
	; (made-ends made) -> world
	;the world the way through a level ends in
	(second (route-walk (first made) (first (second made)))))

(defun board-stack (name &optional grade)
	; (board-stack name [grade]) -> (made ...)
	;the levels of the stack of a name, for a player of a grade, 0 if not
	;said: the hole of each over the start of the next, in the world its way
	;ends in, so there is one way down through all of it
	(setd grade 0)
	(defq start -1 world +side_light)
	(map! (lambda ()
			(defq made (board-level name grade (!) start world))
			(setq start (elem-get (elem-get made +made_board) +board_hole) world (made-ends made))
			made)
		'() 0 +board_levels))

;module
(export-symbols '(route-cover made-ends *board_grades* *board_first* *make_locks* +board_levels board-plan board-level board-stack make-least route-rolls))
(env-pop)
