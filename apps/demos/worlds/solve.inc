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

(import "lib/nav/flood.inc")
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

;how many ways a ball goes, +go_flip for none
(defq +solve_ways (inc +go_flip)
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

(defun solve-state (play way)
	; (solve-state play way) -> num
	;the number of a state, the way it goes kept only if a gap is next and
	;there is speed to be had, to take it at a run
	(defq cell (first play) n (+ cell (if (= (second play) +side_dark) cells 0)))
	(and (/= way +go_flip) (or (not run?) (wall-stops? walls cell way (second play) (elem-get play +play_open)) (not (gap-at? on (cell-by w way cell))))
		(setq way +go_flip))
	(each! (# (setq n (+ (* n held) %0))) (list play) +play_power +play_flips)
	(+ (* (+ (* (+ (* n +solve_ways) way) most) (elem-get play +play_flips)) opens) (elem-get play +play_open)))

(defun solve-play (state)
	; (solve-play state) -> (play way)
	;the state of play of a number, and the way the ball goes
	(defq play (cap +play_size (nums)) open (% state opens) state (/ state opens) flips (% state most) n (/ state most) way (% n +solve_ways) n (/ n +solve_ways) powers (nums))
	(times (const (- +play_flips +play_power)) (push powers (% n held)) (setq n (/ n held)))
	(push play (% n cells) (if (< n cells) +side_light +side_dark))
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
	(unless (gap-at? on cell)
		;come to against a wind, or in glue, it has no run
		(solve-arrive (elem-set (cat play) +play_cell cell) (if (or (solve-blown cell way (second play)) (trick-at? +trick_glue on cell (second play))) +go_flip way))))

(defun solve-roll (play going way)
	; (solve-roll play going way) -> :nil | num
	;the state after a step that way, going the way it was, :nil if it can't
	(defq cell (first play) open (elem-get play +play_open) stops (wall-stops? walls cell way (second play) open) weak (and stops (bits? (wall-at walls cell way) +side_weak)))
	(unless (or (trick-at? +trick_magnet on cell (second play)) (and stops (nand weak (> (elem-get play (play-power +trick_heavy)) 0))) (and (bits? seek +seek_with) (solve-against play way)))
		(if weak (setq play (solve-spend play (play-power +trick_heavy))))
		(defq to (cell-by w way cell))
		(cond
			((not (gap-at? on to)) (solve-to-cell play to way))
			((wall-stops? walls to way (second play) open) :nil)
			;over a gap, thrown, or at a run with no wind against it nor glue
			;under it, to the cell past it
			((eql way (play-throws? w on cell (second play))) (solve-to-cell play (cell-by w way to) way))
			((and (= going way) (not (solve-blown cell way (second play))) (not (trick-at? +trick_glue on cell (second play))) (> (elem-get play (play-power +trick_speed)) 0))
				(solve-to-cell (solve-spend play (play-power +trick_speed)) (cell-by w way to) way)))))

(defun solve-flip (play going)
	; (solve-flip play going) -> :nil | num
	;the state after a switch, :nil if there is none left or it ends a try
	(defq flips (elem-get play +play_flips))
	(when (or (= most 1) (> flips 0))
		(setq play (elem-set (cat play) +play_flips (max 0 (dec flips))))
		(solve-switched (elem-set play +play_world (world-other (second play))) going)))

(defun solve-tame? (cell world)
	; (solve-tame? cell world) -> :t | :nil
	;does a cell do the same to every state come to it in a world: nothing on
	;it that changes what there is to use, nor where it sends to
	(defq tame? (# (nand (item-is? %0 +trait_gives) (/= (first %0) +trick_help))) item (item-at on cell world))
	(or (not item) (and (tame? item)
		(or (not (item-is? item +trait_sends)) (not (defq item (item-at on (elem-get item +item_to) (elem-get item +item_there)))) (tame? item)))))

(defun solve-at (cell dark way)
	; (solve-at cell dark way) -> num
	;where in the adds a step is, from a cell of the light, dark 0, or of
	;the dark, 1: as (flood) has them, the switches after all the rest
	(defq node (+ cell (* dark cells)))
	(if (= way +go_flip) (+ (* cells +worlds +flood_ways) node) (+ (* node +flood_ways) way)))

(defun solve-row (state)
	; (solve-row state) -> nums
	;what every step from a state adds to it, 0 if there is none, for
	;(flood-go): by the rules those that are to be asked, the rest as they are
	(bind '(play going) (solve-play state))
	(defq row (cap +flood_row (nums)) add (# (if %0 (- %0 state) 0)) at (* (/ state unit) +flood_ways)
		flip (elem-get adds (+ (* cells +worlds +flood_ways) (/ state unit))))
	(times +ways (push row (if (> (defq known (elem-get adds (+ at (!)))) +flood_each) known (add (solve-roll play going (!))))))
	(push row (cond (alone? 0) ((and (= most 1) (> flip +flood_each)) flip) ((add (solve-flip play going)))) 0 0
		;stopped, no step of a way through: only those stuck are found by it
		(if (and all? (/= going +go_flip)) (add (solve-state play +go_flip)) 0)))

(defun solve-adds ()
	; (solve-adds) -> nums
	;what each step adds to the number of a state, (solve-at): most are to
	;the cell next to it, 0 if a wall is there, all of those at once. What a
	;thing on a cell does to a ball come to it is asked of the rules, once,
	;whichever way it came. Where it is not the same for every state it is
	;left to be asked, (solve-row): a wall that opens, what changes what
	;there is to use, a gap by either cell, if one may be run at, and the
	;hole, the end of it
	(defq many (length walls) of (# (fill (cap many (nums)) many %0)) twos (of 2)
		;is it a wall that opens, by both bits a ball breaks or a key opens
		opened (nums-min (nums-add (nums-mod (nums-div walls (of +side_weak)) twos) (nums-div walls (of +side_gate_a))) (of 1))
		each_one (nums-scale opened +flood_each)
		by (way-steps w) left (if (> most 1) opens 0)
		;a state with nothing but its switches, less its node
		rest (* (+ (* +go_flip most) (dec most)) opens))
	(bind '(grid_step & & & & & & & & & grid_own_one &ignore) (board-grid w h))
	(defq on_by (nums-scale grid_step unit) flips (apply (const cat) (map (# (nums-scale grid_own_one %0))
		(if alone? '(0 0) (list (- (* cells unit) left) (- (* (neg cells) unit) left))))))
	(defq adds (cat (nums-add (nums-mul (nums-sub (of 1) (nums-mod walls twos)) on_by) each_one)
			(nums-add (nums-mul (nums-sub (of 1) (nums-mod (nums-div walls twos) twos)) on_by) each_one) flips)
		;every step out of a cell in a world, and every one there is into it,
		;by (val from), the state each is from
		out_of (lambda (cell dark val)
			(each (# (elem-set adds (solve-at cell dark %0) val)) (list +go_north +go_east +go_south +go_west)))
		in_to (lambda (cell dark val)
			(each (lambda (step)
					(when (<= 0 (defq from (- cell step)) (dec cells))
						(defq at (solve-at from dark (!)))
						(unless (<= (elem-get adds at) +flood_each) (if (/= (elem-get adds at) 0) (elem-set adds at (val from dark (!)))))))
				by)))
	(each (lambda (item)
			(defq trick (first item) cell (elem-get item +item_cell))
			(each (lambda (world dark)
					(when (bits? (elem-get item +item_world) world)
						(cond
							((= trick +trick_gap)
								(if run? (each (lambda (step)
										(when (<= 0 (defq near (+ cell step)) (dec cells))
											(out_of near dark +flood_each)
											(in_to near dark (lambda (&ignore) +flood_each))
											(unless alone? (elem-set adds (solve-at near (- 1 dark) +go_flip) +flood_each))))
									(push (way-steps w) 0))
									;gone over only as a wind throws it
									(in_to cell dark (lambda (from dark way) (if (eql way (play-throws? w on from world)) +flood_each 0)))))
							((= trick +trick_magnet) (out_of cell dark 0))
							((= trick +trick_wind)
								(when (bits? seek +seek_with)
									(out_of cell dark +flood_each)
									(in_to cell dark (lambda (&ignore) +flood_each))))
							((item-is? item +trait_floor))
							(:t (defq play (nums cell world 0 0 (dec most) 0) to (if (solve-tame? cell world) (solve-arrive (cat play) +go_flip) +flood_each)
									add (lambda (from dark &ignore) (if to (if (= to +flood_each) to (- to (* (+ from (* dark cells)) unit) rest)) 0)))
								(in_to cell dark add)
								;one asleep as its world comes is as no thing
								(unless (or alone? (play-spared? on play))
									(elem-set adds (solve-at cell (- 1 dark) +go_flip)
										(if (and to (/= to +flood_each)) (- (add cell (- 1 dark)) left) (add cell dark))))))))
				(list +side_light +side_dark) '(0 1)))
		;the gaps last, as theirs stand
		(sort (filter (const identity) (cat on)) (# (- (if (= (first %1) +trick_gap) 0 1) (if (= (first %0) +trick_gap) 0 1)))))
	(each (# (out_of hole %0 +flood_each)) '(0 1))
	adds)

(defun solve-route (flood at)
	; (solve-route flood at) -> (step ...)
	;the steps that came to a state from the first, by where it is in the
	;order, those against a wind counted
	(defq out (flood-way flood at))
	(each! (lambda (step)
			(setq at (flood-visit flood at +flood_visit_from))
			(and (<= 0 step (const (dec +ways))) (solve-against (first (solve-play (flood-visit flood at +flood_visit_state))) step) (++ against)))
		(list out) (length out) 0)
	out)

(defun board-solve (board play &optional seek)
	; (board-solve board play [seek]) -> solved
	;the shortest way through a level from a state of play, a +play, as a
	;+solved; seek its +seek bits, none if not given
	(enum-bind +board board w h start hole walls items)
	(setd seek 0)
	(defq cells (* w h) on (board-on board) all? (bits? seek +seek_all) alone? (bits? seek +seek_alone)
		;one more than the most switches there can be, and uses of a power
		most (inc (elem-get board +board_flips)) held 1
		;is there speed, had or to be had
		run? (or (> (elem-get play (play-power +trick_speed)) 0) (some (# (= (first %0) +trick_speed)) items))
		;how many ways the gates may be, each open or not
		opens (<< 1 (reduce (# (if (= (first %1) +trick_key) (max %0 (inc (elem-get %1 +item_way))) %0)) items 0)))
	(if (bits? seek +seek_dodge)
		(setq on (map (# (and %0 (/= (first %0) +trick_enemy) %0)) on)))
	(each! (# (setq held (max held (inc %0)))) (list play) +play_power +play_flips)
	(each (# (setq held (max held (inc (elem-get %0 +item_uses))))) items)
	(defq ;how many states each cell and world may be in
		unit (* held held +solve_ways most opens)
		adds (solve-adds)
		;a use of a power wasted is no step of a way through: with less to
		;use the hole is never nearer, so only those stuck are found by it
		flood (flood adds (* cells +worlds) unit most opens (if all? held 1)
			(list (* held +solve_ways most opens) (* +solve_ways most opens)) all?)
		;the states that end in the hole
		ends (list) against 0 row :nil
		state (if (bits? seek +seek_had) (solve-state play +go_flip) (solve-switched (cat (nums) play) +go_flip)))
	(if state (flood-from flood state))
	(while (and (or all? (empty? ends)) (< (defq i (flood-go flood row)) (flood-count flood)))
		;the other tasks of the node have a turn
		(task-slice)
		(setq state (flood-visit flood i +flood_visit_state) row :nil)
		(cond
			;nor gone on from, and the first come to is the nearest
			((= (% (/ state unit) cells) hole)
				(push ends i)
				(elem-set flood +flood_at (inc i)))
			((setq row (solve-row state)))))
	(list (if (nempty? ends) (solve-route flood (first ends))) (flood-count flood)
		(if all? (flood-lost flood ends) 0) against))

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
			(when (defq item (item-at (board-on board) (first play) (second play)) route (solve-left board play seek))
				(if (or (not item) (item-is? item (const (bit-mask +trait_floor +trait_ends)))) route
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
