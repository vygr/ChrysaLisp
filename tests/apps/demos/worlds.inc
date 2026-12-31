;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the modules of Worlds' tests share: boards that are known, the stacks
; of a name, and what is so of every level of one. The making of a stack is
; what takes the time, so the big ones are of modules of their own
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/worlds/make.inc")
(import "apps/demos/worlds/bot.inc")

(defun ws-board (w h start hole items flips &rest walls)
	; (ws-board w h start hole items flips [wall] ...) -> board
	;a board with a wall round it and none in it but those given, each (cell
	;way bits), that begins, and ends, in the light
	(defq all (fill (cap (* w h +ways) (nums)) (* w h +ways) 0))
	(each! (lambda ()
			(defq cell (!) x (% cell w) y (/ cell w))
			(each (lambda ((edge way)) (if edge (elem-set all (+ (* cell +ways) way) +side_both)))
				(list (list (= y 0) +go_north) (list (= x (dec w)) +go_east) (list (= y (dec h)) +go_south) (list (= x 0) +go_west))))
		'() 0 (* w h))
	(each (lambda ((cell way val)) (wall-set all w cell way val)) walls)
	(list w h start hole all items flips +side_light +side_light))

(defun ws-dark (board)
	; (ws-dark board) -> board
	;with its hole open in the dark
	(elem-set (cat board) +board_exit_in +side_dark))

;the stacks made so far, by name and grade: each is made the once in a
;module, so what asks of a stack is in the module that has it made
(defq ws_stacks (list))
(defun ws-stack (grade &optional name)
	; (ws-stack grade [name]) -> (made ...)
	;"first light" if no name is said
	(setd name "first light")
	(defq key (cat name " " (str grade)))
	(unless (defq had (some (# (if (eql (first %0) key) (second %0))) ws_stacks))
		(push ws_stacks (list key (setq had (board-stack name grade)))))
	had)

(defun ws-amiss (&rest said)
	; (ws-amiss [what want got] ...) -> ((what got) ...)
	;of things asked, each with what is wanted of it, those that are wrong;
	;:t is wanted of a predicate, that gives anything but :nil
	(filter identity (map (lambda ((what want got)) (if (if (eql want :t) got (eql want got)) :nil (list what got))) (partition said 3))))

(defun ws-steps (board &optional play seek)
	; (ws-steps board [play seek]) -> str
	;the shortest way, a letter a step, x a switch, - for no way
	(if (defq route (elem-get (board-solve board (ifn play (board-start board)) (ifn seek 0)) +solved_route))
		(apply (const cat) (cat (list "") (map (# (elem-get "NESWx" %0)) route))) "-"))

(defun ws-replay (board route)
	; (ws-replay board route) -> :t | str
	;the steps gone through again by the rules alone, nothing of the
	;solver's, :t if they end in the hole, else what went wrong
	(enum-bind +board board w h start hole walls items flips)
	(defq cell start world (elem-get board +board_world) speed 0 heavy 0 light 0 weight 0 taken (list) open 0 counted (> flips 0) last_way -1 wrong :nil
		on-cell (lambda (at) (some (# (if (= (elem-get %0 +item_cell) at) %0)) items))
		glued (# (and (defq item (on-cell %0)) (= (first item) +trick_glue) (/= 0 (logand (elem-get item +item_world) world))))
		blown (lambda (at way) (and (defq item (on-cell at)) (= (first item) +trick_wind) (= (elem-get item +item_world) world)
			(= (% (+ (elem-get item +item_way) 2) 4) way)))
		;a use of a weight at the step that wants it, to one so heavy or light
		weigh (lambda (low high)
			(while (and (< weight low) (> heavy 0)) (setq weight (inc weight) heavy (dec heavy)))
			(while (and (> weight high) (> light 0)) (setq weight (dec weight) light (dec light)))
			(<= low weight high))
		climbs (lambda (at way) (and (defq item (on-cell at)) (= (first item) +trick_chute) (/= 0 (logand (elem-get item +item_world) world))
			(= (% (+ (elem-get item +item_way) 2) 4) way)))
		come (lambda ()
			(and (defq item (on-cell cell)) (or (= (first item) +trick_jump) (<= +trick_tunnel (first item) +trick_flipper)) (/= 0 (logand (elem-get item +item_world) world))
				(cond ((or (= (first item) +trick_bridge) (= (first item) +trick_spring)) (weigh -1 0)) ((= (first item) +trick_tunnel) (weigh 0 1)) (:t :t))
				(setq cell (elem-get item +item_to) world (elem-get item +item_there) last_way -1))
			;what is taken works the once
			(when (and (defq item (on-cell cell)) (/= 0 (logand (elem-get item +item_world) world)) (not (find cell taken)))
				(defq trick (first item) uses (elem-get item +item_uses))
				(cond
					((or (= trick +trick_trap) (= trick +trick_enemy) (= trick +trick_gap)) (setq wrong "ended"))
					((= trick +trick_trapdoor) (if (weigh -1 -1) (setq weight 0) (setq wrong "through a trapdoor")))
					((= trick +trick_speed) (push taken cell) (setq speed (+ speed uses)))
					((= trick +trick_key) (setq open (logior open (elem-get '(1 2 4) (elem-get item +item_way)))))
					((= trick +trick_heavy) (push taken cell) (if (= uses 0) (setq weight (min 1 (inc weight))) (setq heavy (+ heavy uses))))
					((= trick +trick_light) (push taken cell) (if (= uses 0) (setq weight (max -1 (dec weight))) (setq light (+ light uses))))
					((= trick +trick_fill) (push taken cell) (setq flips (elem-get board +board_flips)))
					((= trick +trick_drain) (push taken cell) (setq flips (max 0 (dec flips))))))))
	(each (lambda (step)
			(cond
				(wrong)
				((= step +go_flip)
					(and counted (= flips 0) (setq wrong "no switch left"))
					(setq flips (max 0 (dec flips)) world (- +side_both world))
					;what would end it is asleep to a switch
					(unless (and (defq item (on-cell cell)) (item-is? item +trait_ends)) (come)))
				(:t (defq by (elem-get (list (neg w) 1 w -1) step) wall (elem-get walls (+ (* cell 4) step)) to (+ cell by) item (on-cell to))
					(cond
						((= (logand wall world) 0))
						((>= wall 16) (if (= 0 (logand (/ wall 16) open)) (setq wrong "a gate")))
						((and (>= wall +side_weak) (weigh 1 1)) (setq weight 0))
						((setq wrong "a wall")))
					(and (or (climbs cell step) (climbs to step)) (not (weigh -1 0)) (setq wrong "up a ramp"))
					(when (and item (= (first item) +trick_gap))
						(unless (weigh -1 0) (setq wrong "too heavy for a gap"))
						(defq from (on-cell cell) thrown (and from (= (first from) +trick_wind) (/= 0 (logand (elem-get from +item_world) world)) (= (elem-get from +item_way) step)))
						(if (/= 0 (logand world (elem-get walls (+ (* to 4) step)))) (setq wrong "a wall past a gap"))
						(unless thrown
							(if (or (= speed 0) (/= last_way step) (blown cell step) (glued cell)) (setq wrong "a gap"))
							(-- speed))
						(setq to (+ to by)))
					(setq cell to last_way (if (or (blown to step) (glued to)) -1 step))
					(come))))
		route)
	(cond (wrong) ((board-out? board cell world) :t) ("not in the hole")))

(defun ws-cells (board route)
	; (ws-cells board route) -> (cell ...)
	;the cells a way through stops on, one a step
	(defq w (first board) cell (elem-get board +board_start) world (elem-get board +board_world) on (board-on board))
	(map (lambda (step)
			(if (= step +go_flip) (setq world (world-other world)) (setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (= (first item) +trick_gap) (setq cell (cell-by w step cell)))
			(and (defq item (elem-get on cell)) (or (= (first item) +trick_jump) (<= +trick_tunnel (first item) +trick_flipper)) (bits? (elem-get item +item_world) world)
				(setq cell (elem-get item +item_to) world (elem-get item +item_there)))
			cell)
		route))

(defun ws-tunnels (board)
	; (ws-tunnels board) -> ((cell ...) ...)
	;the tunnels of a level, by its walls alone: nothing goes by their sides
	;or their end in either world, but for the last cell's one side, which
	;is a wall in the world that their mouth is open in
	(defq w (first board) walls (elem-get board +board_walls) out (list)
		solid (# (= (logand (wall-at walls %0 %1) +side_both) +side_both)))
	(each! (lambda ()
			(defq cell (!))
			(each (lambda (way)
					(defq back (way-back way) left (way-left way) right (way-right way))
					(each (lambda ((door other))
							(defq side (wall-at walls cell door))
							(when (and (<= +side_light side +side_dark) (solid cell way) (solid cell other) (= (wall-at walls cell back) 0))
								(defq run (list cell) at (cell-by w back cell))
								(while (and (solid at left) (solid at right) (= (wall-at walls at back) 0))
									(push run at) (setq at (cell-by w back at)))
								(and (solid at left) (solid at right) (= (wall-at walls at back) (world-other side))
									(push out (reverse (push run at))))))
						(list (list left right) (list right left))))
				(list +go_north +go_east +go_south +go_west)))
		'() 0 (* w w))
	out)

(defun ws-stack-right (grade)
	; (ws-stack-right grade)
	;every level of the stack of a grade of player: its way goes through, it
	;is not done in one world, and its start is the hole of the one before
	(defq name (cat "grade " (str grade)) stack (ws-stack grade) before :nil)
	(test-note name)
	(assert-list-eq (cat name ", the ways through its levels") '() (ws-amiss
		"each goes through" :t (every (# (eql (ws-replay (first %0) (elem-get (elem-get %0 +made_solved) +solved_route)) :t)) stack)
		"none in one world" :t (every (# (eql (ws-steps (first %0) :nil +seek_alone) "-")) (if (= grade 0) (rest stack) stack))
		"no short way to a hole" :t (every (# (>= (route-rolls (first (second %0))) (make-least (board-plan grade (!))))) stack)
		"each over as much of its board as is asked" :t
			(every (# (>= (route-cover (first %0) (first (second %0))) (elem-get (board-plan grade (!)) +plan_cover))) stack)
		"each there with a pad working the once" :t (every (# (board-once? (first %0) (first (second %0)))) stack)
		;but for one that shuts a shorter way
		"of what is met on a way all but one in fifty are on it" :t
			(progn (defq met 0 off 0) (each (lambda (made)
				(defq board (first made) on (board-on board) cell_ways (ways-all (first board) (first board)) been (ws-cells board (first (second made))))
				(each (lambda (item)
						(when (find (first item) *make_forced*)
							(++ met)
							(if (notany (# (find %0 been)) (cat (list (elem-get item +item_to)) (item-run (first board) on item))) (++ off))))
					(elem-get board +board_items))) stack) (<= (* off 50) met))
		"nowhere stuck where none may be" :t
			(every (# (or (elem-get (board-plan grade (!)) +plan_stuck) (= 0 (elem-get (elem-get %0 +made_solved) +solved_stuck)))) stack)))
	(assert-list-eq (cat name ", each from and to where it was said to be before any was made")
		(stack-plan "first light" grade) (map (# (map (lambda (field) (elem-get (first %0) field)) (list +board_start +board_hole +board_world +board_exit_in))) stack))
	(assert-list-eq (cat name ", what its levels are made of") '() (ws-amiss
		"each hole is open in the one world the next begins in" :t
			(every (# (= (elem-get (first %0) +board_exit_in) (elem-get (first %1) +board_world))) (most stack) (rest stack))
		"all are of a size, each start the hole before" :t
			(every (lambda (made)
					(enum-bind +board (first made) w h start hole)
					(defq from before)
					(setq before hole)
					(and (= w h (elem-get (board-plan grade 0) +plan_span)) (or (not from) (= from start))))
				stack)
		"a bridge is straight, over a wall at each end, and nothing is under it" :t
			(every (lambda (made)
					(defq board (first made) w (first board) walls (elem-get board +board_walls) on (board-on board))
					(every (lambda ((trick cell world way uses to &ignore))
							(or (/= trick +trick_bridge) (progn
								(defq step (if (= (/ cell w) (/ to w)) 1 w) step (if (< to cell) (neg step) step) long (/ (- to cell) step)
									way (cond ((= step 1) +go_east) ((= step -1) +go_west) ((> step 0) +go_south) (+go_north)))
								(and (> long 1) (= to (+ cell (* long step))) (wall-stops? walls cell way world) (wall-stops? walls to (way-back way) world)
									(every (# (not (elem-get on (+ cell (* step %0))))) (map! (const !) '() 1 long))))))
						(elem-get board +board_items)))
				stack)
		"each that is to have a tunnel has, and its way goes by one" :t
			(every (# (defq dug (ws-tunnels (first %0))) (or (= (elem-get (board-plan grade (!)) +plan_tunnels) 0)
				(and (nempty? dug) (some (lambda (run) (find (last run) (ws-cells (first %0) (first (second %0))))) dug)))) stack))))

(defun ws-pads-wrong (grade)
	; (ws-pads-wrong grade) -> (cell | :two ...)
	;the pads of the levels of a stack that share a cell, and the winds with
	;a wall ahead of them in their world, which would send the ball back
	(reduce (lambda (out made)
		(defq board (first made) walls (elem-get board +board_walls) cells (map (const second) (elem-get board +board_items)))
		(if (/= (length cells) (length (reduce (# (if (find %1 %0) %0 (push %0 %1))) cells (list)))) (push out :two))
		(each (lambda ((trick cell world way &ignore)) (and (= trick +trick_wind) (wall-stops? walls cell way world) (push out cell)))
			(elem-get board +board_items))
		out)
	(ws-stack grade) (list)))

(defun ws-keys-wrong (grade)
	; (ws-keys-wrong grade) -> ((gates keys) ...)
	;the levels of a stack that have a gate with no key
	(reduce (lambda (out made)
		(defq board (first made) gates (list) keys (list))
		(each (# (if (>= %0 +side_gate_a) (if (find %0 gates) :nil (push gates %0)))) (elem-get board +board_walls))
		(each (# (if (= (first %0) +trick_key) (push keys (wall-gate (elem-get %0 +item_way))))) (elem-get board +board_items))
		(if (some (# (not (find %0 keys))) gates) (push out (list gates keys)))
		out)
	(ws-stack grade) (list)))

(defun ws-plays (&rest pairs)
	; (ws-plays (feel grade ...) ...)
	;the ball itself, tilted, switched and its powers used by the bot, goes
	;the way found in every level, however the level feels: in each of those
	;feels, by its place in *feels*, every level of the stacks of those grades
	(each (lambda ((feel &rest grades))
			(each (lambda (grade)
					(assert-list-eq (cat "the bot plays them all in " (elem-get '("wood" "water" "gravel" "wet") feel) ", grade " (str grade)) (map! (lambda () :t) '() 0 +board_levels)
						(map (lambda (made)
								(task-slice)
								(bot-play (first made) (elem-get *feels* feel) (elem-get (elem-get made +made_solved) +solved_route) +double_1))
							(ws-stack grade))))
				grades))
		pairs))
