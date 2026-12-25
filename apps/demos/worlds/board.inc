;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a level of Worlds: a board of cells, a ball rolled over it by tilting it
; from its start to its hole, and two worlds in the one place, light and
; dark, the ball in both and the player seeing one at a time
;
; Each world is a maze of its own: a wall stops the ball in the world it is
; of, and is not there in the other. One of steel is there in both, so no
; switch goes by it, as a gap in the floor and a weak wall are; and a gate
; is, till the ball comes to the key of it, a pad in one world that opens
; it in both, for as long as the try lasts. All else, a
; trap, an enemy, a wind, a power, is in one world too. A
; power is taken in its own world, has so many uses, and is used in either
; as the player clicks: speed over a gap, taken at a run, weight through a
; weak wall. One taken is there to be taken again, its uses made up to what
; they were, so a use wasted is never lost for good.
;
; What ends a try does so to a ball that rolls onto it. One that is under
; the ball as it comes to its world by a switch is asleep till the ball is
; off it, (play-spared?): what is there was not to be seen.
;
; A jump sends the ball to a cell and a world: to the same cell in the other
; world, to another cell in the same, or both at once. Sent onto another
; jump it stays there, so two may send to each other. A tunnel is a jump
; under the floor of the one world, there and back, a mouth at each end, and
; a bridge is one over its walls, straight, a ramp at each end. A magnet
; holds a ball that comes to it: it is rolled off only in the other world. A
; spring is a jump that flings the ball straight on, over the walls, and is
; not to be come back by; and a flipper one that bats it along the floor.
; A crusher shuts across a passage and opens again, all the while: to the
; solver it is no more than floor, and a ball in it as it shuts is lost. So
; is a laser, two beams that come and go, and a ball that touches one. A furnace is
; floor as well, of a stretch of cells: it heats the ball, which melts if
; it is too long in there, and cools once it is out. A slope is floor of a
; stretch of cells too, that leans to one side, and a chute leans the way it
; goes, up a step and then down all along it. Neither ends a try: what does is
; what a ball that is not leant against it rolls off into.
;
; Here is what a level is, how one is read, and what each trick does to the
; state of play, *tricks*, the once: ./solve.inc finds the way through a
; level by it and ./roll.inc plays one by it, so a trick added there is
; known to both. ./make.inc makes levels of a seed.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")

;which world a thing or a wall is of, one or both, and the one the player
;is in; a wall may be weak as well, or of steel, or one of the gates
(bits +side 0
	(bit light dark weak steel gate_a gate_b gate_c))
;the ways out of a cell, going round, so one's opposite is two on; and the
;switch to the other world, a step as they are, and so is what is had where
;the ball is already
(enums +go 0
	(enum north east south west flip here))
;what is on a cell: a gap in the floor; what ends a try, a trap and where an
;enemy goes; a wind along a way; the two powers; a jump; and what fills the
;switches there are left, and takes one; and the key of a gate
(enums +trick 0
	(enum none gap)
	(group deadly
		(enum trap enemy))
	(enum wind)
	(group power
		(enum speed heavy))
	(enum jump fill drain key help glue tunnel bridge magnet spring flipper crusher laser furnace slope chute))
;a thing of a level: what, a +trick, on which cell, in which world, the way
;a wind goes or which gate a key is of, how many uses a power has, and the cell and the world a jump
;sends to
(enums +item 0
	(enum trick cell world way uses to there))
;a level: how many cells across and down, the cells it starts at and its
;hole, its walls, a cell's four, its ways, one after another, each 0 or its
;+side bits, its things, how many switches it has, 0 as many as wanted, and
;the world it begins in
(enums +board 0
	(enum w h start hole walls items flips world))
;a state of play: the cell the ball is on, the world the player is in, the
;uses left of each power, the switches left, and the gates open, a bit each
(enums +play 0
	(enum cell world)
	(erange power 2)
	(enum flips open))
;what has come to be: a power or a switch taken, a jump, a leap begun, a weak
;wall gone through, a gate opened, a help earned; and the end of a try, in
;the hole or not
(enums +said 0
	(enum took jumped leapt broke opened helped)
	(group ended
		(enum won lost)))
;what a trick is: it ends a try; it sends the ball elsewhere, and in a
;straight line from it, so it goes on that way; it comes and goes, so it is
;waited for; it leans; it is no more than how the ball may go, so nothing is
;had by coming to it; it is to be taken and does no harm; and it is shown
;by its sign
(bits +trait 0
	(bit ends sends straight timed leans floor gives sign))
;a trick: what it does to a state of play as the ball comes to it in its
;world, (take item play board) -> :nil | said, and its traits
(enums +rule 0
	(enum take traits))

(defq +side_both (bit-mask +side_light +side_dark) +worlds 2 +ways +go_flip
	;what of a wall is one that a ball breaks or a key opens
	+side_opens (bit-mask +side_weak +side_gate_a +side_gate_b +side_gate_c)
	;how many gates a level may have, and how far up a wall's bits theirs are
	+gates_most 3 +gate_shift 4)

(defun board-item (trick cell world &optional way uses to there)
	; (board-item trick cell world [way uses to there]) -> item
	;a thing of a level, a +item, what it has no need of left out
	(list trick cell world (ifn way +go_north) (ifn uses 0) (ifn to cell) (ifn there world)))

(defun way-back (way)
	; (way-back way) -> way
	;the opposite way
	(logxor way 2))

(defun way-left (way)
	; (way-left way) -> way
	;the way to the left of one
	(logand (dec way) (const (dec +ways))))

(defun way-right (way)
	; (way-right way) -> way
	(logand (inc way) (const (dec +ways))))

(defun world-other (world)
	; (world-other world) -> world
	(logxor world +side_both))

(defun way-steps (w)
	; (way-steps w) -> (num ...)
	;how far on the next cell is each way, on a board w across
	(list (neg w) 1 w -1))

(defun cell-by (w way cell)
	; (cell-by w way cell) -> cell
	;the cell next to one, on a board w across, that way
	(+ cell (elem-get (way-steps w) way)))

(defun way-to (w cell to)
	; (way-to w cell to) -> :nil | way
	;the way from a cell to one next to it, :nil if it is not
	(find (- to cell) (way-steps w)))

(defun wall-at (walls cell way)
	; (wall-at walls cell way) -> num
	(elem-get walls (+ (* cell +ways) way)))

(defun wall-stops? (walls cell way world &optional open)
	; (wall-stops? walls cell way world [open]) -> :t | :nil
	;is there a wall there in that world, the gates open, a +play_open, not
	;counted, none if not said
	(defq val (wall-at walls cell way))
	(and (bits? val world) (or (not open) (= 0 (logand (>> val +gate_shift) open)))))

(defun wall-open? (walls cell way world)
	; (wall-open? walls cell way world) -> :t | :nil
	;is there no wall there in that world, nor one that opens or breaks
	(= 0 (logand (wall-at walls cell way) (logior world +side_opens))))

(defun wall-stays? (val world)
	; (wall-stays? val world) -> :t | :nil
	;is a wall, by its bits, there in that world, and to stay
	(and (bits? val world) (= 0 (logand val +side_opens))))

(defun wall-gate (which)
	; (wall-gate which) -> +side bits
	;a gate, by its number from 0
	(+ +side_both (<< +side_gate_a which)))

(defun board-alike? (board)
	; (board-alike? board) -> :t | :nil
	;are its two worlds the same: nothing on it, and no wall in one only
	(and (empty? (elem-get board +board_items))
		(every (# (or (= %0 0) (= %0 +side_both))) (elem-get board +board_walls))))

(defun wall-set (walls w cell way val)
	; (wall-set walls w cell way val)
	;the wall between two cells, set on both sides of it
	(elem-set walls (+ (* cell +ways) way) val)
	(elem-set walls (+ (* (cell-by w way cell) +ways) (way-back way)) val))

(defun board-start (board &optional world)
	; (board-start board [world]) -> play
	;the state of play a level begins in, in the world it is to, or in that
	;its ball dropped to it in
	(nums (elem-get board +board_start) (ifn world (elem-get board +board_world)) 0 0 (elem-get board +board_flips) 0))

(defun play-power (trick)
	; (play-power trick) -> num
	;where a state of play has the uses left of a power
	(+ trick (const (- +play_power +trick_power_first))))

(defun take-nothing (&ignore)
	; (take-nothing item play board) -> :nil
	:nil)

(defun take-end (&ignore)
	; (take-end item play board) -> said
	+said_lost)

(defun take-power (item play &ignore)
	; (take-power item play board) -> said
	;its uses made up to as many as it gives
	(defq i (play-power (first item)))
	(elem-set play i (max (elem-get play i) (elem-get item +item_uses)))
	+said_took)

(defun take-jump (item play &ignore)
	; (take-jump item play board) -> said
	(elem-set play +play_cell (elem-get item +item_to))
	(elem-set play +play_world (elem-get item +item_there))
	+said_jumped)

(defun take-fill (item play board)
	; (take-fill item play board) -> said
	(elem-set play +play_flips (elem-get board +board_flips))
	+said_took)

(defun take-drain (item play &ignore)
	; (take-drain item play board) -> said
	(elem-set play +play_flips (max 0 (dec (elem-get play +play_flips))))
	+said_took)

(defun take-key (item play &ignore)
	; (take-key item play board) -> :nil | said
	;its gate opened, nothing said of one that is
	(defq was (elem-get play +play_open) open (logior was (<< 1 (elem-get item +item_way))))
	(when (/= open was)
		(elem-set play +play_open open)
		+said_opened))

(defun take-help (&ignore)
	; (take-help item play board) -> said
	;nothing to a state of play, so no way through needs one
	+said_helped)

;every trick, a +rule each, in the order of +trick
(defq *tricks* (list
	;none, gap
	(list (const take-nothing) 0)
	(list (const take-end) +trait_floor)
	;trap, enemy
	(list (const take-end) (bit-mask +trait_ends +trait_sign))
	(list (const take-end) (bit-mask +trait_ends +trait_sign))
	;wind, speed, heavy
	(list (const take-nothing) (bit-mask +trait_floor +trait_sign))
	(list (const take-power) (bit-mask +trait_gives +trait_sign))
	(list (const take-power) (bit-mask +trait_gives +trait_sign))
	;jump, fill, drain, key, help
	(list (const take-jump) (bit-mask +trait_sends +trait_sign))
	(list (const take-fill) (bit-mask +trait_gives +trait_sign))
	(list (const take-drain) (bit-mask +trait_gives +trait_sign))
	(list (const take-key) (bit-mask +trait_gives +trait_sign))
	(list (const take-help) (bit-mask +trait_gives +trait_sign))
	;glue, tunnel, bridge, magnet
	(list (const take-nothing) (bit-mask +trait_floor +trait_sign))
	(list (const take-jump) (bit-mask +trait_sends +trait_sign))
	(list (const take-jump) (bit-mask +trait_sends +trait_straight))
	(list (const take-nothing) (bit-mask +trait_floor +trait_sign))
	;spring, flipper
	(list (const take-jump) (bit-mask +trait_sends +trait_straight +trait_sign))
	(list (const take-jump) (bit-mask +trait_sends +trait_straight +trait_sign))
	;crusher, laser, furnace, slope, chute
	(list (const take-nothing) (bit-mask +trait_floor +trait_timed))
	(list (const take-nothing) (bit-mask +trait_floor +trait_timed))
	(list (const take-nothing) +trait_floor)
	(list (const take-nothing) (bit-mask +trait_floor +trait_leans))
	(list (const take-nothing) (bit-mask +trait_floor +trait_leans))))

(defun item-is? (item trait)
	; (item-is? item trait) -> :t | :nil
	;is a thing, or a list that begins with its trick, of any of some +trait
	(/= 0 (logand (elem-get (elem-get *tricks* (first item)) +rule_traits) trait)))

(defun board-on (board)
	; (board-on board) -> (:nil | item ...)
	;what is on each cell of a level
	(enum-bind +board board w h items)
	(defq on (fill (cap (* w h) (list)) (* w h) :nil))
	(each (# (elem-set on (elem-get %0 +item_cell) %0)) items)
	on)

(defun board-used? (board cell)
	; (board-used? board cell) -> :t | :nil
	;is there anything on a cell, in either world, the start, the hole and
	;where a jump comes out with it, so a look leaves its floor plain there
	(or (= cell (elem-get board +board_start)) (= cell (elem-get board +board_hole))
		(some (# (or (= cell (elem-get %0 +item_cell)) (= cell (elem-get %0 +item_to)))) (elem-get board +board_items))))

(defun item-at (on cell world)
	; (item-at on cell world) -> :nil | item
	;what is on a cell in that world
	(and (defq item (elem-get on cell)) (bits? (elem-get item +item_world) world) item))

(defun trick-at? (trick on cell world)
	; (trick-at? trick on cell world) -> :t | :nil
	;is a trick on a cell in that world
	(and (defq item (item-at on cell world)) (= (first item) trick)))

(defun gap-at? (on cell)
	; (gap-at? on cell) -> :t | :nil
	;is a cell a gap, as it is in both worlds
	(and (defq item (elem-get on cell)) (= (first item) +trick_gap)))

(defun play-throws? (w on cell world)
	; (play-throws? w on cell world) -> :nil | way
	;does a cell throw the ball over a gap, in that world: a wind that blows
	;at one, and the way it does
	(and (defq item (item-at on cell world)) (= (first item) +trick_wind)
		(gap-at? on (cell-by w (elem-get item +item_way) cell))
		(elem-get item +item_way)))

(defun play-slope (on cell world)
	; (play-slope on cell world) -> :nil | item
	;the slope or the chute a cell of a board is of in that world, if it is
	(and (<= 0 cell) (< cell (length on)) (defq item (item-at on cell world)) (item-is? item +trait_leans) item))

(defun play-spared? (on play)
	; (play-spared? on play) -> :t | :nil
	;is what is where the ball is, come to by a switch, asleep: what ends a
	;try, a crusher and a laser too
	(and (defq item (item-at on (first play) (second play))) (item-is? item (const (bit-mask +trait_ends +trait_timed)))))

(defun play-timed? (on cell world)
	; (play-timed? on cell world) -> :nil | trick
	;what there is on a cell in that world to be waited for, a crusher or a
	;laser
	(and (defq item (item-at on cell world)) (item-is? item +trait_timed) (first item)))

(defun play-come (board on play)
	; (play-come board on play) -> :nil | said
	;the ball come to a cell, or to its world: what is there done to the
	;state of play, in place; sent on by a jump, what is where it lands
	;too, but for another jump
	(when (defq item (item-at on (first play) (second play)))
		(defq said (apply (elem-get (elem-get *tricks* (first item)) +rule_take) (list item play board)))
		(and (eql said +said_jumped) (defq item (item-at on (first play) (second play))) (not (item-is? item +trait_sends))
			(eql (apply (elem-get (elem-get *tricks* (first item)) +rule_take) (list item play board)) +said_lost)
			(setq said +said_lost))
		said))

(defun ways-all (w h)
	; (ways-all w h) -> ((way ...) ...)
	;the ways from each cell of a board that stay on it
	(map! (lambda ()
			(defq x (% (!) w) y (/ (!) w))
			(filter (lambda (way)
					(case way (+go_north (> y 0)) (+go_east (< x (dec w))) (+go_south (< y (dec h))) (:t (> x 0))))
				(list +go_north +go_east +go_south +go_west)))
		'() 0 (* w h)))

(defun grid-tables (w h)
	; (grid-tables w h) -> (nums ...)
	;of each way out of each cell of a board, four to a cell: how far on it
	;goes; the cell it is from; the one it goes to, its own if it is off the
	;board; is it on it, 1 or 0; a 1 for each; which way it is; the same way
	;out of the cell it goes to; the way back from there; and its number.
	;Then of each cell a 0, a 1, and itself; and by how far on a step goes,
	;from the least there is, which way that is
	(defq by (way-steps w) step (nums) here (nums) there (nums) inside (nums) own (nums)
		which (nums) next (nums) back (nums) count (nums) by_step (fill (cap (inc (* w 2)) (nums)) (inc (* w 2)) 0))
	(each (# (elem-set by_step (+ w %0) (!))) by)
	(each! (lambda (ways)
			(defq cell (!))
			(push own cell)
			(each! (lambda (on)
					(defq in (if (find (!) ways) 1 0))
					(push step on) (push here cell) (push inside in)
					(push there (defq to (+ cell (* on in)))) (push which (!)) (push count (+ (* cell +ways) (!)))
					(push next (+ (* to +ways) (!))) (push back (+ (* to +ways) (way-back (!)))))
				(list by)))
		(list (ways-all w h)))
	(list step here there inside (fill (cap (length step) (nums)) (length step) 1) which next back count
		(fill (cap (length own) (nums)) (length own) 0) (fill (cap (length own) (nums)) (length own) 1) own by_step))

;the last board's, (board-grid), and what it is across and down
(defq *grid_kept* (list 0 0 :nil))

(defun board-grid (w h)
	; (board-grid w h) -> (nums ...)
	;the (grid-tables) of a board, kept, for the next asked for is most often
	;as large. Not to be changed
	(bind '(kept_w kept_h kept) *grid_kept*)
	(cond
		((and (= w kept_w) (= h kept_h)) kept)
		(:t (elem-set *grid_kept* 2 (defq out (grid-tables w h)))
			(elem-set (elem-set *grid_kept* 0 w) 1 h)
			out)))
