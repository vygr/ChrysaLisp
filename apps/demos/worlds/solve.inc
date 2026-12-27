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
; is next that way, as a gap is taken only at a run, the gates open, and what
; the ball weighs, where that may change: then there are three of each cell
; in each world, a layer for each weight. A step rolls to the next
; cell, leaps a gap, or switches worlds; and a use may be wasted anywhere,
; which no way through needs, but leaves a state that must have one too. A
; use of a weight is made at the step that wants it, (play-suited).
;
; What is taken is thought to be there to be taken again, as which of them
; were is far too much to keep in a state. In play it is not: a pad works
; the once. So what is spent is left off the board that is asked of,
; (board-less), no try that has a way is ever said to be lost, and is a
; way one that takes none twice for what it gives is told by going along it,
; (board-once?).
;
; The ways into what ends a try are left out, so the way found never needs
; an enemy timed, and is there however they move. But a try in play is lost
; only if a player can do nothing more, +seek_dodge, and that is never to be
; said of one who can: there the enemies are gone by, and all else a ball
; may do is allowed it, (solve-loose), though the way found asks none of it.
; What acts at the middle of its cell may be left at the side it came in by
; or at a corner, but not gone past between two walls; speed takes it over
; any gap, whichever way it came; a heavy one may climb a chute at a run; and
; a crusher may take its weight. What is allowed that can't be done costs no
; more than a try that is lost and not said to be.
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

(defun solve-node (cell dark weight)
	; (solve-node cell dark weight) -> num
	;which node of the flood a cell is, of the light, dark 0, or the dark, 1,
	;for a ball of that weight
	(+ cell (* cells (+ dark (if (= layers 1) 0 (* (inc weight) +worlds))))))

(defun solve-state (play way)
	; (solve-state play way) -> num
	;the number of a state, the way it goes kept only if a gap is next and
	;there is speed to be had, to take it at a run
	(defq cell (first play) n (solve-node cell (if (= (second play) +side_dark) 1 0) (elem-get play +play_weight)))
	;or of a try that may be lost the way it came onto what is there
	(and (/= way +go_flip) (not loose?) (or (not run?) (wall-stops? walls cell way (second play) (elem-get play +play_open)) (not (gap-at? on (cell-by w way cell))))
		(setq way +go_flip))
	(each! (# (setq n (+ (* n %1) (min %0 (dec %1))))) (list (slice play +play_power +play_flips) holds))
	(+ (* (+ (* (+ (* n +solve_ways) way) most) (elem-get play +play_flips)) opens) (elem-get play +play_open)))

(defun solve-play (state)
	; (solve-play state) -> (play way)
	;the state of play of a number, and the way the ball goes
	(defq play (cap +play_size (nums)) open (% state opens) state (/ state opens) flips (% state most) n (/ state most) way (% n +solve_ways) n (/ n +solve_ways) powers (nums))
	(reach (# (push powers (% n %0)) (setq n (/ n %0))) holds)
	(push play (% n cells) (if (even? (/ n cells)) +side_light +side_dark))
	(reach (# (push play %0)) powers)
	(list (push play flips open (if (= layers 1) 0 (dec (/ n (* cells +worlds))))) way))

(defun solve-arrive (play way)
	; (solve-arrive play way) -> :nil | num
	;the state of the ball come to a cell, or to its world, :nil a try ended
	(and (defq item (item-at on (first play) (second play))) swaps? (setq play (apply (const play-suited) (cat (list play) (item-weights item)))))
	(defq melts (and item (not loose?) (= (first item) +trick_furnace) (not (play-fits? play item))))
	(defq said (play-come board on play had_once))
	;by what should send it, but does not for what it weighs, is no way
	;through, nor is by what melts it if it stays, but a try that has none but
	;that is not lost
	(unless (or (eql said +said_lost) melts (and (eql said +said_refused) (not loose?)))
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
	(unless (or (trick-at? +trick_magnet on cell (second play)) (and stops (not weak))
			;a wall that is broken wants one that is heavy, and takes it
			(and weak (/= (elem-get (setq play (play-suited play 1 1)) +play_weight) 1))
			(and (bits? seek +seek_with) (solve-against play way)))
		(if weak (setq play (elem-set (cat play) +play_weight 0)))
		(defq to (cell-by w way cell) light_only (or (gap-at? on to) (play-climbs? w on cell way (second play))))
		(if light_only (setq play (play-suited play -1 0)))
		(cond
			((and light_only (> (elem-get play +play_weight) 0)) :nil)
			((not (gap-at? on to)) (solve-to-cell play to way))
			((wall-stops? walls to way (second play) open) :nil)
			;over a gap, thrown, or at a run with no wind against it nor glue
			;under it, to the cell past it
			((eql way (play-throws? w on cell (second play))) (solve-to-cell play (cell-by w way to) way))
			((and (= going way) (not (solve-blown cell way (second play))) (not (trick-at? +trick_glue on cell (second play))) (> (elem-get play (play-power +trick_speed)) 0))
				(solve-to-cell (solve-spend play (play-power +trick_speed)) (cell-by w way to) way)))))

(defun solve-flip (play going)
	; (solve-flip play going) -> :nil | num
	;the state after a switch, :nil if there is none left, or none to be made
	;there, or it ends a try
	(defq flips (elem-get play +play_flips))
	(when (and (board-flips? board (first play)) (or (= most 1) (> flips 0)))
		(setq play (elem-set (cat play) +play_flips (max 0 (dec flips))))
		(solve-switched (elem-set play +play_world (world-other (second play))) going)))

(defun solve-tame? (cell world)
	; (solve-tame? cell world) -> :t | :nil
	;does a cell do the same to every state come to it in a world: nothing on
	;it that changes what there is to use, nor where it sends to, nor asks a
	;weight that a use may give
	(defq tame? (# (nor (and (item-is? %0 +trait_gives) (/= (first %0) +trick_help) (nand (find (first %0) (list +trick_heavy +trick_light)) (= (elem-get %0 +item_uses) 0)))
			(and swaps? (/= 2 (reduce (const -) (reverse (item-weights %0)))))))
		item (item-at on cell world))
	(or (not item) (and (tame? item)
		(or (not (item-is? item +trait_sends)) (not (defq item (item-at on (elem-get item +item_to) (item-sends item world)))) (tame? item)))))

(defun solve-at (cell dark way)
	; (solve-at cell dark way) -> num
	;where in the adds a step is, from a (solve-node) of the weight in hand:
	;as (flood) has them, the switches after all the rest
	(defq node (solve-node cell dark weight))
	(if (= way +go_flip) (+ (* cells +worlds layers +flood_ways) node) (+ (* node +flood_ways) way)))

(defun solve-acts? (item)
	; (solve-acts? item) -> :t | :nil
	;does a thing act on a ball that comes to its middle, or hold or drop it
	(or (not (item-is? item +trait_floor)) (= (first item) +trick_gap) (= (first item) +trick_magnet)))

(defun solve-step (play way)
	; (solve-step play way) -> :nil | num
	;the state of a ball that may do all it can gone on to the next cell that
	;way, what is there to be had yet
	(bind '(cell world &ignore) play)
	(defq open (elem-get play +play_open) weak :nil)
	(unless (and (wall-stops? walls cell way world open)
			(or (not (setq weak (bits? (wall-at walls cell way) +side_weak)))
				(/= (elem-get (setq play (play-suited play 1 1)) +play_weight) 1)))
		(setq play (elem-set (cat play) +play_cell (defq to (cell-by w way cell))))
		(if weak (elem-set play +play_weight 0))
		(solve-state play (if (and (defq item (item-at on to world)) (solve-acts? item)) way +go_flip))))

(defun solve-leap (play way)
	; (solve-leap play way) -> :nil | num
	;the state of a ball at the edge of a gap gone over it, and over any past
	;it, thrown there or with a use of speed
	(bind '(cell world &ignore) play)
	(defq open (elem-get play +play_open) play (play-suited play -1 0) thrown (eql way (play-throws? w on (cell-by w (way-back way) cell) world)))
	(when (and (<= (elem-get play +play_weight) 0) (or thrown (> (elem-get play (play-power +trick_speed)) 0)))
		(unless thrown (setq play (solve-spend play (play-power +trick_speed))))
		(while (and cell (gap-at? on cell))
			(setq cell (unless (wall-stops? walls cell way world open) (cell-by w way cell))))
		(if cell (solve-state (elem-set (cat play) +play_cell cell)
			(if (and (defq item (item-at on cell world)) (solve-acts? item)) way +go_flip)))))

(defun solve-loose (state)
	; (solve-loose state) -> nums
	;as (solve-row), of a try that may be lost: every step a ball could take,
	;what is not a step put with those to be gone on from, as no way is asked.
	;The way it came is kept while what is on its cell is not had: it may
	;have that, or go back, or off at a side that is open
	(bind '(play came) (solve-play state))
	(bind '(cell world &ignore) play)
	(defq item (item-at on cell world) act (and item (solve-acts? item)) near (and act (/= came +go_flip)) gap (and act (= (first item) +trick_gap))
		open (elem-get play +play_open) shut? (# (wall-stops? walls cell %0 world open))
		between (and near (shut? (way-left came)) (shut? (way-right came)))
		row (cap +flood_row (nums)) add (# (if %0 (- %0 state) 0)))
	(times +ways (push row (cond
		((nand near (= (!) came)) (add (solve-step play (!))))
		(gap (add (solve-leap play (!))))
		(between 0)
		((add (solve-step play (!)))))))
	;to the other world, and what is there had, or not; what is here had; and
	;the weight gone to a crusher
	(defq flips (elem-get play +play_flips) other :nil)
	(and (board-flips? board cell) (or (= most 1) (> flips 0))
		(setq other (elem-set (elem-set (cat play) +play_flips (max 0 (dec flips))) +play_world (world-other world))))
	(each (# (if %0 (flood-from flood %0))) (list
		(and near (not (item-is? item +trait_floor)) (solve-arrive play +go_flip))
		(and item (= (first item) +trick_crusher) (> (elem-get play +play_weight) 0) (solve-state (elem-set (cat play) +play_weight 0) came))
		(if other (solve-state other came))))
	(push row (if other (add (solve-switched other +go_flip)) 0) 0 0 0))

(defun solve-row (state)
	; (solve-row state) -> nums
	;what every step from a state adds to it, 0 if there is none, for
	;(flood-go): by the rules those that are to be asked, the rest as they are
	(bind '(play going) (solve-play state))
	(defq row (cap +flood_row (nums)) add (# (if %0 (- %0 state) 0)) at (* (/ state unit) +flood_ways)
		flip (elem-get adds (+ (* cells +worlds layers +flood_ways) (/ state unit))))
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
	(defq each_layer (# (apply (const cat) (map! (lambda () %0) '() 0 layers)))
		adds (cat (each_layer (cat (nums-add (nums-mul (nums-sub (of 1) (nums-mod walls twos)) on_by) each_one)
			(nums-add (nums-mul (nums-sub (of 1) (nums-mod (nums-div walls twos) twos)) on_by) each_one))) (each_layer flips))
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
	(each (lambda (weight) (each (lambda (item)
			(defq trick (first item) cell (elem-get item +item_cell))
			(each (lambda (world dark)
					(when (bits? (elem-get item +item_world) world)
						(cond
							;all of it asked, (solve-loose)
							(loose?
								(when (or (solve-acts? item) (= trick +trick_crusher))
									(out_of cell dark +flood_each)
									(in_to cell dark (lambda (&ignore) +flood_each))
									(elem-set adds (solve-at cell (- 1 dark) +go_flip) +flood_each)))
							((= trick +trick_gap)
								(if run? (each (lambda (step)
										(when (<= 0 (defq near (+ cell step)) (dec cells))
											(out_of near dark +flood_each)
											(in_to near dark (lambda (&ignore) +flood_each))
											(unless alone? (elem-set adds (solve-at near (- 1 dark) +go_flip) +flood_each))))
									(push (way-steps w) 0))
									;gone over only as a wind throws it
									(in_to cell dark (lambda (from dark way) (if (and (eql way (play-throws? w on from world)) (or swaps? (<= weight 0))) +flood_each 0)))))
							((= trick +trick_magnet) (out_of cell dark 0))
							((= trick +trick_wind)
								(when (bits? seek +seek_with)
									(out_of cell dark +flood_each)
									(in_to cell dark (lambda (&ignore) +flood_each))))
							;up a chute only if it is not heavy
							((and (= trick +trick_chute) (> weight 0))
								(defq up (way-back (elem-get item +item_way)) val (if swaps? +flood_each 0))
								(each (lambda (from)
										(and (<= 0 from (dec cells)) (/= (elem-get adds (defq at (solve-at from dark up))) 0)
											(elem-set adds at val)))
									(list cell (cell-by w (elem-get item +item_way) cell))))
							;no light ball goes into a long furnace, but by a use of a weight
							((and (= trick +trick_furnace) (< weight (first (item-weights item))))
								(defq barred (if swaps? +flood_each 0))
								(in_to cell dark (lambda (&ignore) barred))
								(unless alone? (elem-set adds (solve-at cell (- 1 dark) +go_flip) barred)))
							((item-is? item +trait_floor))
							(:t (defq play (nums cell world 0 0 0 (dec most) 0 weight) to (if (solve-tame? cell world) (solve-arrive (cat play) +go_flip) +flood_each)
									add (lambda (from dark &ignore) (if to (if (= to +flood_each) to (- to (* (solve-node from dark weight) unit) rest)) 0)))
								(in_to cell dark add)
								;one asleep as its world comes is as no thing
								(unless (or alone? (play-spared? on play))
									(elem-set adds (solve-at cell (- 1 dark) +go_flip)
										(if (and to (/= to +flood_each)) (- (add cell (- 1 dark)) left) (add cell dark))))))))
				(list +side_light +side_dark) '(0 1)))
		;the gaps last, as theirs stand
		(sort (filter (const identity) (cat on)) (# (- (if (= (first %1) +trick_gap) 0 1) (if (= (first %0) +trick_gap) 0 1)))))
			(out_of hole (if (= exit_in +side_dark) 1 0) +flood_each)
			;no switch on the hole, nor on its lid, (board-flips?)
			(each (# (elem-set adds (solve-at hole %0 +go_flip) 0)) '(0 1)))
		(if (= layers 1) '(0) '(-1 0 1)))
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

(defun solve-walk (state route)
	; (solve-walk state route) -> :t | :nil
	;does a way go through from a state, each pad working the once
	(defq spend (# (while (nempty? had_once) (elem-set on (pop had_once) %0))))
	(spend :nil)
	(each (lambda (step)
			(when state
				(bind '(play going) (solve-play state))
				(setq state (if (= step +go_flip) (solve-flip play going) (solve-roll play going step)))
				(spend :nil)))
		route)
	(and state (progn (bind '((cell world &ignore) &ignore) (solve-play state)) (board-out? board cell world))))

(defun board-solve (board play &optional seek walk came)
	; (board-solve board play [seek walk came]) -> solved | :t | :nil
	;the shortest way through a level from a state of play, a +play, as a
	;+solved; seek its +seek bits, none if not given. Or with a way through,
	;is it one that is there with each pad working the once. Or the way the
	;ball came onto what is on its cell, that is not had yet, with +seek_dodge
	(enum-bind +board board w h start hole walls items flips world exit_in)
	(setd seek 0)
	(defq cells (* w h) exit_node (if (= exit_in +side_dark) (+ hole cells) hole) on (board-on board) all? (bits? seek +seek_all) alone? (bits? seek +seek_alone) loose? (bits? seek +seek_dodge)
		;one more than the most switches there can be, and uses of a power
		most (inc (elem-get board +board_flips))
		;of each power one more than the most there can be, and is any of a
		;weight, and may what the ball weighs change
		holds (map (lambda (trick)
				(inc (max (elem-get play (play-power trick))
					(min +uses_most (reduce (# (if (= (first %1) trick) (+ %0 (elem-get %1 +item_uses)) %0)) items 0)))))
			(list +trick_speed +trick_heavy +trick_light))
		held (reduce (const max) holds 1)
		swaps? (some (# (> (elem-get holds (- (play-power %0) +play_power)) 1)) (list +trick_heavy +trick_light))
		layers (if (or swaps? (/= (elem-get play +play_weight) 0) (some (# (find (first %0) (list +trick_heavy +trick_light))) items)) 3 1)
		;the cells of the pads that worked, where that is the once
		had_once (if walk (list))
		;is there speed, had or to be had
		run? (or (> (elem-get play (play-power +trick_speed)) 0) (some (# (= (first %0) +trick_speed)) items))
		;how many ways the gates may be, each open or not
		opens (<< 1 (reduce (# (if (= (first %1) +trick_key) (max %0 (inc (elem-get %1 +item_way))) %0)) items 0)))
	(if loose?
		(setq on (map (# (and %0 (/= (first %0) +trick_enemy) %0)) on)))
	;the flood has one number for how many of any there may be, to waste them
	(if all? (setq holds (map (# (if (= %0 1) 1 held)) holds)))
	(defq ;how many states each node may be in, and how far apart those with a use
		;more of each power are
		unit (* (reduce (const *) holds 1) +solve_ways most opens)
		apart unit strides (map (# (setq apart (/ apart %0))) holds)
		;of the powers there are to be had, no more than two are wasted
		wasted (reduce! (# (if (> %1 1) (push %0 %2) %0)) (list holds strides) (list))
		state (cond (came (solve-state play came)) ((bits? seek +seek_had) (solve-state play +go_flip)) ((solve-switched (cat (nums) play) +go_flip))))
	(if walk (solve-walk state walk)
	(defq adds (solve-adds)
		;a use of a power wasted is no step of a way through: with less to
		;use the hole is never nearer, so only those stuck are found by it
		flood (flood adds (* cells +worlds layers) unit most opens (if all? held 1)
			(slice (cat wasted wasted '(1 1)) 0 2) all?)
		;the states that end in the hole
		ends (list) against 0 row :nil)
	(if state (flood-from flood state))
	(while (and (or all? (empty? ends)) (< (defq i (flood-go flood row)) (flood-count flood)))
		;the other tasks of the node have a turn
		(task-slice)
		(setq state (flood-visit flood i +flood_visit_state) row :nil)
		(cond
			;nor gone on from, and the first come to is the nearest
			((= (% (/ state unit) (* cells +worlds)) exit_node)
				(push ends i)
				(elem-set flood +flood_at (inc i)))
			((setq row (if loose? (solve-loose state) (solve-row state))))))
	(list (if (nempty? ends) (solve-route flood (first ends))) (flood-count flood)
		(if all? (flood-lost flood ends) 0) against)))

(defun board-once? (board route)
	; (board-once? board route) -> :t | :nil
	;does a way through a level, from its start, go through with each pad
	;working the once
	(board-solve board (board-start board) 0 route))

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
	;is there nothing left that a ball could do to get to the hole from a
	;state of play, (solve-loose). If what is under it is not had, it may be
	;near any side of its cell
	(defq item (item-at (board-on board) (first play) (second play)) flips (elem-get play +play_flips)
		out? (# (first (board-solve board play (const (bit-mask +seek_dodge +seek_had)) :nil %0))))
	(cond
		;held, it goes nowhere but to the other world
		((and had item (= (first item) +trick_magnet))
			(or (and (> (elem-get board +board_flips) 0) (= flips 0))
				(progn (setq play (elem-set (elem-set (cat play) +play_world (world-other (second play))) +play_flips (max 0 (dec flips))))
					(not (out? +go_flip)))))
		((or had (not item) (not (solve-acts? item))) (not (out? +go_flip)))
		((notany out? (list +go_north +go_east +go_south +go_west)))))

;module
(export-symbols '(board-solve board-once? board-left board-lost?))
(env-pop)
