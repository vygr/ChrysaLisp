(report-header "Worlds: the levels of a stack made of its name, each with a way through both its worlds, and the solver's answers on boards that are known")

(import "apps/demos/worlds/make.inc")
(import "apps/demos/worlds/asked.inc")
(import "apps/demos/worlds/bot.inc")

(defun ws-board (w h start hole items flips &rest walls)
	; (ws-board w h start hole items flips [wall] ...) -> board
	;a board with a wall round it and none in it but those given, each (cell
	;way bits)
	(defq all (fill (cap (* w h +ways) (nums)) (* w h +ways) 0))
	(each! (lambda ()
			(defq cell (!) x (% cell w) y (/ cell w))
			(each (lambda ((edge way)) (if edge (elem-set all (+ (* cell +ways) way) +side_both)))
				(list (list (= y 0) +go_north) (list (= x (dec w)) +go_east) (list (= y (dec h)) +go_south) (list (= x 0) +go_west))))
		'() 0 (* w h))
	(each (lambda ((cell way val)) (wall-set all w cell way val)) walls)
	(list w h start hole all items flips +side_light))

;the stacks made so far, by grade: each is made the once
(defq ws_stacks (map (const (lambda (&ignore) :nil)) *board_grades*))
(defun ws-stack (grade)
	; (ws-stack grade) -> (made ...)
	(unless (elem-get ws_stacks grade) (elem-set ws_stacks grade (board-stack "first light" grade)))
	(elem-get ws_stacks grade))

(defun ws-steps (board &optional play seek)
	; (ws-steps board [play seek]) -> str
	;the shortest way, a letter a step, x a switch, - for no way
	(if (defq route (elem-get (board-solve board (ifn play (board-start board)) (ifn seek 0)) +solved_route))
		(apply (const cat) (cat (list "") (map (# (elem-get "NESWx" %0)) route))) "-"))

;five cells in a row, the ball at one end and the hole at the other; of
;two ways as short it is the one that rolls first
(assert-eq "a row is rolled along" "EEEE" (ws-steps (ws-board 5 1 0 4 '() 0)))
(assert-eq "a wall of the world not seen lets it by" "EEEE" (ws-steps (ws-board 5 1 0 4 '() 0 (list 1 +go_east +side_dark))))
(defq ws_trap (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 0))
(assert-eq "a trap is gone by in the other world" "ExEEE" (ws-steps ws_trap))
(assert-eq "and not in its own" "-" (ws-steps ws_trap :nil +seek_alone))
(assert-eq "a trap in each, a switch between them" "xEExEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 3 +side_dark)) 0)))
(assert-eq "two side by side, by a switch onto the first" "xExEEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 2 +side_dark)) 0)))
(assert-eq "an enemy is no way through" "-" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_enemy 2 +side_both)) 0)))
(assert-eq "but may be dodged" "EEEE" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_enemy 2 +side_both)) 0) :nil +seek_dodge))

;speed is had in the dark, used in the light, over a gap taken at a run
(defq ws_gap (board-item +trick_gap 3 +side_both) ws_speed (board-item +trick_speed 1 +side_dark :nil 1)
	ws_leap (ws-board 6 1 0 5 (list ws_speed ws_gap) 0) ws_blown (ws-board 6 1 0 5 (list ws_speed ws_gap (board-item +trick_wind 2 +side_dark +go_west)) 0))
(assert-eq "a gap with no speed" "-" (ws-steps (ws-board 6 1 0 5 (list ws_gap) 0)))
(assert-eq "a wind against it is gone through" "EEEE" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_wind 2 +side_light +go_west)) 0)))
(assert-eq "speed taken in the dark" 5 (length (ws-steps ws_leap)))
(assert-eq "a wind against the run in the dark, so back to the light for it" 6 (length (ws-steps ws_blown)))
(assert-eq "no run at it from a stand next to it" "-" (ws-steps (ws-board 3 1 0 2 (list (board-item +trick_gap 1 +side_both)) 0) (nums 0 +side_light 1 0 0 0)))
(assert-eq "weight goes through a weak wall" "EE"
	(ws-steps (ws-board 3 1 0 2 '() 0 (list 0 +go_east (bit-mask +side_both +side_weak))) (nums 0 +side_light 0 1 0 0)))

;a wall across the row, gone past by a jump, in one world or into the other
(defq ws_across (list 2 +go_east +side_both))
(assert-eq "a jump to another cell" "EEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_light)) 0 ws_across)))
(assert-eq "a jump there and into the other world, past a trap of this one" "EEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_dark) (board-item +trick_trap 3 +side_light)) 0 ws_across)))
(assert-eq "a jump onto a trap is no way" "-"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_both :nil 0 3 +side_dark) (board-item +trick_trap 3 +side_dark)) 0 ws_across)))
(assert-eq "two jumps to each other do not go round" "EEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_light) (board-item +trick_jump 3 +side_light :nil 0 2 +side_light)) 0 ws_across)))

;switches run out, and more are had; the state of play is what is asked of
(assert-eq "one switch is enough for one trap" "ExEEE" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1)))
(defq ws_one (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 3 +side_dark)) 1))
(assert-eq "and not for two" "-" (ws-steps ws_one))
(assert-eq "one that fills them is" "xEExEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 3 +side_dark) (board-item +trick_fill 2 +side_dark)) 1)))
(assert-eq "a jump to where it is, in the other world, is a switch for none" "EEEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 1 +side_light :nil 0 1 +side_dark) (board-item +trick_trap 2 +side_light)) 1)))
(assert-true "a try with a switch left is not lost" (not (board-lost? (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 1 +side_light 0 0 1 0))))
(assert-true "with it wasted, it is" (board-lost? (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 1 +side_light 0 0 0 0)))
(assert-true "past the trap, it is not" (not (board-lost? (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 3 +side_light 0 0 0 0))))
(assert-eq "the states with no way are counted" 0 (elem-get (board-solve ws_leap (board-start ws_leap) +seek_all) +solved_stuck))
(assert-true "a use that can be wasted for good leaves some" (> (elem-get (board-solve ws_one (board-start ws_one) +seek_all) +solved_stuck) 0))

(defun ws-replay (board route)
	; (ws-replay board route) -> :t | str
	;the steps gone through again by the rules alone, nothing of the
	;solver's, :t if they end in the hole, else what went wrong
	(enum-bind +board board w h start hole walls items flips)
	(defq cell start world (elem-get board +board_world) speed 0 heavy 0 open 0 counted (> flips 0) last_way -1 wrong :nil
		on-cell (lambda (at) (some (# (if (= (elem-get %0 +item_cell) at) %0)) items))
		blown (lambda (at way) (and (defq item (on-cell at)) (= (first item) +trick_wind) (= (elem-get item +item_world) world)
			(= (% (+ (elem-get item +item_way) 2) 4) way)))
		come (lambda ()
			(and (defq item (on-cell cell)) (= (first item) +trick_jump) (/= 0 (logand (elem-get item +item_world) world))
				(setq cell (elem-get item +item_to) world (elem-get item +item_there) last_way -1))
			(when (and (defq item (on-cell cell)) (/= 0 (logand (elem-get item +item_world) world)))
				(defq trick (first item) uses (elem-get item +item_uses))
				(cond
					((or (= trick +trick_trap) (= trick +trick_enemy) (= trick +trick_gap)) (setq wrong "ended"))
					((= trick +trick_speed) (setq speed (max speed uses)))
					((= trick +trick_key) (setq open (logior open (elem-get '(1 2 4) (elem-get item +item_way)))))
					((= trick +trick_heavy) (setq heavy (max heavy uses)))
					((= trick +trick_fill) (setq flips (elem-get board +board_flips)))
					((= trick +trick_drain) (setq flips (max 0 (dec flips))))))))
	(each (lambda (step)
			(cond
				(wrong)
				((= step +go_flip)
					(and counted (= flips 0) (setq wrong "no switch left"))
					(setq flips (max 0 (dec flips)) world (- +side_both world))
					;what would end it is asleep to a switch
					(unless (and (defq item (on-cell cell)) (<= +trick_deadly_first (first item) +trick_deadly_last)) (come)))
				(:t (defq by (elem-get (list (neg w) 1 w -1) step) wall (elem-get walls (+ (* cell 4) step)) to (+ cell by) item (on-cell to))
					(cond
						((= (logand wall world) 0))
						((>= wall 16) (if (= 0 (logand (/ wall 16) open)) (setq wrong "a gate")))
						((and (>= wall +side_weak) (> heavy 0)) (-- heavy))
						((setq wrong "a wall")))
					(when (and item (= (first item) +trick_gap))
						(defq from (on-cell cell) thrown (and from (= (first from) +trick_wind) (/= 0 (logand (elem-get from +item_world) world)) (= (elem-get from +item_way) step)))
						(if (/= 0 (logand world (elem-get walls (+ (* to 4) step)))) (setq wrong "a wall past a gap"))
						(unless thrown
							(if (or (= speed 0) (/= last_way step) (blown cell step)) (setq wrong "a gap"))
							(-- speed))
						(setq to (+ to by)))
					(setq cell to last_way (if (blown to step) -1 step))
					(come))))
		route)
	(cond (wrong) ((= cell hole) :t) ("not in the hole")))

;every level of a stack for each grade of player: its way goes through, it
;is not done in one world, and its start is the hole of the one before
(each! (lambda ()
		(defq grade (!) name (cat "grade " (str grade)) stack (ws-stack grade) before :nil)
		(test-note name)
		(assert-eq (cat name ", its levels") +board_levels (length stack))
		(assert-list-eq (cat name ", each way goes through") (map (lambda (&ignore) :t) stack)
			(map (# (ws-replay (first %0) (elem-get (elem-get %0 +made_solved) +solved_route))) stack))
		(assert-true (cat name ", none in one world")
			(every (# (eql (ws-steps (first %0) :nil +seek_alone) "-")) (if (= grade 0) (rest stack) stack)))
		(assert-true (cat name ", no short way to a hole") (every (# (>= (route-rolls (first (second %0))) (make-least (board-plan grade (!))))) stack))
		(assert-true (cat name ", each way over as much of its board as is asked")
			(every (# (>= (route-cover (first %0) (first (second %0))) (elem-get (board-plan grade (!)) +plan_cover))) stack))
		(assert-true (cat name ", a way from the other world too")
			(every (# (first (board-solve (first %0) (board-start (first %0) (logxor (elem-get (first %0) +board_world) +side_both))))) stack))
		(assert-list-eq (cat name ", each begun in the world the way before it ends in")
			(cat (list +side_light) (map! (const made-ends) (list stack) 0 -2)) (map (# (elem-get (first %0) +board_world)) stack))
		(assert-true (cat name ", nowhere stuck where none may be")
			(every (# (or (elem-get (board-plan grade (!)) +plan_stuck) (= 0 (elem-get (elem-get %0 +made_solved) +solved_stuck)))) stack))
		(assert-true (cat name ", all of a size, each start the hole before")
			(every (lambda (made)
					(enum-bind +board (first made) w h start hole)
					(defq from before)
					(setq before hole)
					(and (= w h (elem-get (board-plan grade 0) +plan_span)) (or (not from) (= from start))))
				stack))
		(task-slice))
	'() 0 (length *board_grades*))
(assert-list-eq "the first level of all is the same in both worlds, and no other is" (list :t :nil :nil :nil)
	(map! (# (if (board-alike? (first %0)) :t)) (list (cat (slice (ws-stack 0) 0 3) (ws-stack 1))) 0 4))
(assert-list-eq "a grade past the last is the last" (board-plan (dec (length *board_grades*)) 3) (board-plan 99 3))

;the ball itself, tilted, switched and its powers used by the bot, goes the
;way found in every level, however the level feels, each feel in the stacks
;of two grades
(each (lambda (feel ws_feel)
		(test-note ws_feel)
		(each (lambda (grade)
				(assert-list-eq (cat "the bot plays them all in " ws_feel ", grade " (str grade)) (map! (lambda () :t) '() 0 +board_levels)
					(map (lambda (made)
							(task-slice)
							(bot-play (first made) feel (elem-get (elem-get made +made_solved) +solved_route) +double_1))
						(ws-stack grade))))
			(list (!) (inc (!)))))
	*feels* '("wood" "water" "gravel" "wet"))

;what is not done right is not let by: a gap with no speed, and a trap
(defun ws-roll (board want)
	; (ws-roll board want) -> :nil | said
	;a ball rolled east at a full tilt for ten seconds, the first said that
	;is wanted
	(defq try (Roll board (first *feels*)) out :nil)
	(times 1200 (unless out (setq out (some (# (if (find %0 want) %0)) (. try :step +roll_dt +double_1 +double_0)))))
	out)
(assert-eq "a ball rolled along a row goes in the hole" +said_won (ws-roll (ws-board 5 1 0 4 '() 0) (list +said_won +said_lost)))
(assert-list-eq "a wall holds the ball in its own world, not in the other, and one of steel in both" (list +said_won :nil :nil :nil)
	(map (lambda ((side flip))
			(defq try (Roll (ws-board 5 1 0 4 '() 0 (list 1 +go_east side)) (first *feels*)) out :nil)
			(if flip (. try :switch))
			(times 1200 (unless out (setq out (some (# (if (= %0 +said_won) %0)) (. try :step +roll_dt +double_1 +double_0)))))
			out)
		(list (list +side_dark :nil) (list +side_dark :t) (list (bit-mask +side_light +side_dark +side_steel) :nil) (list (bit-mask +side_light +side_dark +side_steel) :t))))
(assert-eq "a gap with no speed is fallen in" +said_lost (ws-roll (ws-board 5 1 0 4 (list (board-item +trick_gap 2 +side_both)) 0) (list +said_won +said_lost)))
(assert-eq "a trap ends a try" +said_lost (ws-roll ws_trap (list +said_won +said_lost)))
(defun ws-time (board feel)
	; (ws-time board feel) -> num
	;how many steps a ball takes to roll east into the hole at a full tilt,
	;-1 not in thirty seconds
	(defq try (Roll board feel) out -1)
	(times 3600 (and (= out -1) (find +said_won (. try :step +roll_dt +double_1 +double_0)) (setq out (!))))
	out)
(defq ws_wind (lambda (way) (ws-board 6 1 0 5 (list (board-item +trick_wind 2 +side_light way) (board-item +trick_wind 3 +side_light way)) 0)))
(assert-list-eq "a wind speeds what goes with it and slows what goes against it, and lets it by" (map (lambda (&ignore) :t) *feels*)
	(map (lambda (feel)
			(bind '(with none against) (map (# (ws-time %0 feel)) (list (ws_wind +go_east) (ws-board 6 1 0 5 '() 0) (ws_wind +go_west))))
			(if (< 0 with none against) :t (list with none against))) *feels*))
(assert-list-eq "a wind blows a ball its way with no tilt" (list "N" "E" "S" "W")
	(map (lambda (way)
			(defq try (Roll (ws-board 3 3 4 0 (list (board-item +trick_wind 4 +side_light way)) 0) (first *feels*)))
			(times 60 (. try :step +roll_dt +double_0 +double_0))
			(bind '(x & z) (. try :place))
			(setq x (n2i (* (- x (const (n2d 1.5))) (const (n2d 100)))) z (n2i (* (- z (const (n2d 1.5))) (const (n2d 100)))))
			(cond ((< z 0 ) (if (= x 0) "N" "?")) ((> z 0) (if (= x 0) "S" "?")) ((> x 0) "E") ((< x 0) "W") ("none")))
		(list +go_north +go_east +go_south +go_west)))
(assert-list-eq "a run at a gap with a wind against it does not clear it" (map (lambda (&ignore) +said_lost) *feels*)
	(map (lambda (feel)
			(defq try (Roll (ws-board 6 1 0 5 (list (board-item +trick_speed 1 +side_light :nil 1) (board-item +trick_wind 2 +side_light +go_west) (board-item +trick_gap 3 +side_both)) 0) feel) out :nil)
			(times 3600 (unless out
				(if (> (. try :uses +trick_speed) 0) (. try :use +trick_speed))
				(setq out (some (# (if (find %0 (list +said_won +said_lost)) %0)) (. try :step +roll_dt +double_1 +double_0)))))
			out) *feels*))
(defq ws_throw (# (ws-board 5 5 %0 24 (list (board-item +trick_wind %0 +side_light %1) (board-item +trick_gap (cell-by 5 %1 %0) +side_both)) 0)))
(assert-list-eq "an arrow before a pit throws the ball over it, whatever its tilt, with no power" '(2 2 2 2 2 2 2 2)
	(map (lambda ((lean way))
			(defq try (Roll (ws_throw 12 way) (first *feels*)) to (cell-by 5 way (cell-by 5 way 12)) said (list))
			(times 90 (each (# (push said %0)) (. try :step +roll_dt (n2d (* lean (elem-get '(0 1 0 -1) way))) (n2d (* lean (elem-get '(-1 0 1 0) way))))))
			(+ (if (find +said_leapt said) 1 0) (if (and (= (. try :cell) to) (not (find +said_lost said))) 1 0)))
		(list (list 0 +go_north) (list 0 +go_east) (list 0 +go_south) (list 0 +go_west) (list -1 +go_north) (list -1 +go_east) (list -1 +go_south) (list -1 +go_west))))
(assert-eq "not in the other world" +said_lost (ws-roll (ws-board 5 1 0 4 (list (board-item +trick_wind 1 +side_dark +go_east) (board-item +trick_gap 2 +side_both)) 0) (list +said_lost +said_won)))
(assert-eq "it is a way for the solver, with no speed" "EEEE"
	(ws-steps (ws-board 6 1 0 5 (list (board-item +trick_wind 2 +side_light +go_east) (board-item +trick_gap 3 +side_both)) 0)))
(assert-eq "but by a switch where its world is not the one it is in" "EExEE"
	(ws-steps (ws-board 6 1 0 5 (list (board-item +trick_wind 2 +side_dark +go_east) (board-item +trick_gap 3 +side_both)) 0)))
(assert-eq "a jump is taken" +said_jumped
	(ws-roll (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_dark)) 0 ws_across) (list +said_jumped)))
(assert-true "a feel that goes slower is slower" (< (. (Roll ws_trap (elem-get *feels* +feels_water)) :top) (. (Roll ws_trap (elem-get *feels* +feels_wood)) :top)))
(assert-eq "a name makes the one stack" (str (board-stack "First  Light")) (str (ws-stack 0)))
(assert-true "and another name another" (nql (str (first (board-stack "worlds"))) (str (first (ws-stack 0)))))

;what a child is asked for, and its answers, as strings
(defq ws_stack (ws-stack 1) ws_made (elem-get ws_stack 6) ws_level (asked-done (ask-level 3 "first light" 1 6 (elem-get (first ws_made) +board_start) (elem-get (first ws_made) +board_world))))
(assert-list-eq "an answer has the number of what was asked for" (list +want_level 3) (list (getf ws_level +answer_want) (getf ws_level +answer_num)))
(defun ws-flat (made)
	; (ws-flat made) -> str
	;a level made as text, a list of numbers and a vector of them the same
	(bind '(board (route &rest solved) switched) made)
	(str (map (# (if (num? %0) %0 (map (# (if (num? %0) %0 (map (const identity) %0))) %0))) board) (map (const identity) route) solved switched))
(assert-eq "a level a child makes is that of the stack" (ws-flat ws_made) (ws-flat (second (answer-level ws_level))))
(assert-eq "and so is its first, asked for with no start" (ws-flat (first ws_stack)) (ws-flat (second (answer-level (asked-done (ask-level 3 "first light" 1 0 -1 +side_light))))))
(defq ws_way (answer-way (asked-done (ask-solve 4 (first ws_made) (board-start (first ws_made))))))
(assert-true "a child's way through is one" (and (not (first ws_way)) (eql :t (ws-replay (first ws_made) (second ws_way)))))
(assert-list-eq "a try that is lost is, and has no way" (list :t :nil)
	(answer-way (asked-done (ask-solve 4 (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 1 +side_light 0 0 0 0)))))

;a wall and the box's edge are seen from the side as well as from over: the
;upright faces of a level one cell deep with a wall across it, by the way
;they face, each where it is
(import "apps/demos/worlds/shape.inc")
(defun ws-uprights (mesh skin)
	(defq out (list))
	(each (lambda ((x y z nx ny nz part &ignore))
			(and (= part skin) (< (abs (n2d ny)) +double_1/2) (not (find (defq way (str (list (n2i (* (n2d nx) +double_2)) (n2i (* (n2d nz) +double_2))))) out)) (push out way)))
		(partition mesh 9))
	(length out))
(assert-eq "a wall has the two long sides it is seen by" 2 (ws-uprights (shape-walls (ws-board 2 1 0 1 '() 0 (list 0 +go_east +side_both)) +side_both) (n2f +skin_wall)))
(assert-eq "the box's edge has all four sides" 4 (ws-uprights (shape-floor (ws-board 2 2 0 1 '() 0)) (n2f +skin_frame)))

;a ball rolled into a wall knocks on it, by what it is made of, and one
;rolling along a wall does not
(defun ws-knock (side lean_x lean_z)
	(defq try (Roll (ws-board 5 1 0 4 '() 0 (list 1 +go_east side)) (first *feels*)) out (list))
	(times 240 (. try :step +roll_dt lean_x lean_z) (if (defq knock (. try :knocked)) (push out (second knock))))
	(sort (reduce (# (if (find %1 %0) %0 (push %0 %1))) out (list))))
(defq ws_steel (bit-mask +side_light +side_dark +side_steel))
(assert-list-eq "a wall is knocked on" (list +side_light) (ws-knock +side_light +double_1 +double_0))
(assert-list-eq "and one of steel as steel" (list ws_steel) (ws-knock ws_steel +double_1 +double_0))
(assert-eq "a wall of the other world is not" :nil (find +side_dark (ws-knock +side_dark +double_1 +double_0)))
(assert-list-eq "a ball held to a wall is quiet" '() (progn
	(defq try (Roll (ws-board 5 1 0 4 '() 0) (first *feels*)) out (list))
	(times 60 (. try :step +roll_dt +double_0 +double_1))
	(. try :knocked)
	(times 120 (. try :step +roll_dt +double_1/4 +double_1) (if (defq knock (. try :knocked)) (push out knock)))
	out))

;what may happen has a row each, and every sound of one is there to load
(import "apps/demos/worlds/happen.inc")
(assert-eq "each thing that happens has its row" +hap_size (length *happens*))
(assert-eq "and each floor" +floor_size (length *floors*))
(assert-true "what is said of one is a title and its words" (every (# (eql (empty? (first %0)) (empty? (second %0)))) *happens*))
(assert-true "what ends a try is said" (every (const happen-told) (list +hap_trap +hap_enemy +hap_gap +hap_stuck)))
;all of it said to no audio service, or to one: begun, each heard, the
;ball rolled, blown, knocked and stopped, and ended
(assert-list-eq "a wall is known by its knock" (list +hap_wood +hap_steel +hap_weak) (progn
	(happen-start)
	(each (lambda (&ignore) (happen-heard (!) +double_0 (const (n2d 0.001)))) *happens*)
	(each (lambda (&ignore) (happen-roll (!) +double_1/10 :t +double_0) (happen-roll (!) +double_0 :nil +double_0)) *floors*)
	(defq out (map (# (happen-knock (const (n2d 0.01)) %0 +double_0)) (list +side_light (bit-mask +side_both +side_steel) (bit-mask +side_both +side_weak))))
	(happen-end)
	out))

;a switch forced by a wall, onto a trap not to be seen: asleep till the
;ball is off it, for the solver as for the ball
(defq ws_asleep (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 0 (list 2 +go_east +side_dark)))
(assert-eq "a trap switched onto is rolled off" "ExExEE" (ws-steps ws_asleep))
(assert-eq "the bot does it" :t (bot-play ws_asleep (first *feels*) (first (board-solve ws_asleep (board-start ws_asleep)))))
(assert-true "a ball on one is not lost" (not (board-lost? ws_asleep (nums 2 +side_light 0 0 0 0))))
(assert-list-eq "stood on it is safe, rolled off and back on it is not" (list :nil :t :nil +said_lost) (progn
	(defq try (Roll ws_asleep (first *feels*)) go (lambda (n lean) (defq out :nil) (times n (setq out (ifn out (some (# (if (= %0 +said_lost) %0)) (. try :step +roll_dt lean +double_0))))) out))
	(. try :switch)
	(until (>= (first (. try :place)) (const (n2d 2.4))) (go 1 +double_1))
	(nums-scale (. try :vel) +double_0 (. try :vel))
	(until (. try :ready?) (go 1 +double_0))
	(. try :switch)
	(list (go 240 +double_0) (. try :spared?) (progn (until (>= (first (. try :place)) (const (n2d 3.1))) (go 1 +double_1)) (if (. try :spared?) :t)) (go 480 +double_-1))))

;a try kept and gone on with: where the ball was, its world, its powers and
;switches, a power that was running still to be used
(assert-list-eq "a try goes on from where it was kept" (list :t :t :nil :nil) (progn
	(defq board (ws-board 5 1 0 4 (list (board-item +trick_speed 1 +side_light :nil 2)) 3) try (Roll board (first *feels*)) more (Roll board (first *feels*)))
	(until (>= (first (. try :place)) (const (n2d 2.3))) (. try :step +roll_dt +double_1 +double_0))
	(. try :use +trick_speed)
	(. try :switch)
	(defq kept (. try :kept))
	(. more :resume kept)
	(list (eql (str (. more :play)) (str (nums 2 +side_dark 2 0 2 0))) (< (roll-far (. more :place) (. try :place)) (const (n2d 0.002)))
		(. (Roll board (first *feels*)) :resume '()) (. (Roll board (first *feels*)) :resume '(99000 500 1 0 0 0)))))

;the pads of the levels of two grades: no two on a cell, and none that blows
;has a wall ahead of it in its world, which would send the ball back
(assert-list-eq "a wind blows somewhere, and a cell has one thing" '() (reduce (lambda (out made)
		(defq board (first made) walls (elem-get board +board_walls) cells (map (const second) (elem-get board +board_items)))
		(if (/= (length cells) (length (reduce (# (if (find %1 %0) %0 (push %0 %1))) cells (list)))) (push out :two))
		(each (lambda ((trick cell world way &ignore)) (and (= trick +trick_wind) (wall-stops? walls cell way world) (push out cell)))
			(elem-get board +board_items))
		out)
	(cat (ws-stack 0) (ws-stack 2) (ws-stack 4)) (list)))

;so rough, the bot knocks on the walls it comes to at a corner
(defun ws-knocks (made rough)
	(defq board (first made) try (Roll board (first *feels*)) bot (Bot board try (elem-get (elem-get made +made_solved) +solved_route) rough) out :nil knocks 0)
	(until out
		(bind '(x z) (. bot :lean))
		(setq out (. bot :on (. try :step +roll_dt x z) +roll_dt))
		(if (. try :knocked) (setq knocks (inc knocks))))
	knocks)
(assert-true "a rough bot knocks on more walls than one not" (> (reduce (# (+ %0 (ws-knocks %1 +double_1))) (ws-stack 2) 0) (+ 3 (reduce (# (+ %0 (ws-knocks %1 :nil))) (ws-stack 2) 0))))

;a gate shut in both worlds, till its key is come to in the one it is in
(defq ws_gates (ws-board 5 2 1 4 (list (board-item +trick_key 0 +side_dark 0)) 0 (list 2 +go_east (wall-gate 0)) (list 7 +go_east +side_both)))
(assert-eq "a wall's bits have the gates' from there up" (<< 1 +gate_shift) +side_gate_a)
(assert-eq "a gate is opened by its key, in the other world" 6 (length (ws-steps ws_gates)))
(assert-eq "and not by that of another" "-" (ws-steps (ws-board 5 2 1 4 (list (board-item +trick_key 0 +side_dark 1)) 0 (list 2 +go_east (wall-gate 0)) (list 7 +go_east +side_both))))
(assert-eq "nor in the world the key is not in" "-" (ws-steps ws_gates :nil +seek_alone))
(assert-eq "open already it is gone by" "EEE" (ws-steps ws_gates (nums 1 +side_light 0 0 0 1)))
(assert-eq "the way there goes through" :t (ws-replay ws_gates (first (board-solve ws_gates (board-start ws_gates)))))
(assert-eq "the bot does it" :t (bot-play ws_gates (first *feels*) (first (board-solve ws_gates (board-start ws_gates))) +double_1))
(assert-list-eq "the ball is held by it, opens it once, and is let by, and so when gone on with" (list (wall-gate 0) (list +said_opened) :t :t) (progn
	(defq try (Roll ws_gates (first *feels*)) more (Roll ws_gates (first *feels*)) ws_rolled (lambda (try n lean) (defq out (list)) (times n (setq out (cat out (. try :step +roll_dt lean +double_0)))) out))
	(ws_rolled try 240 +double_1)
	(defq knock (second (. try :knocked)))
	(. try :switch)
	(defq opened (filter (# (= %0 +said_opened)) (ws_rolled try 600 +double_-1)) kept (. try :kept))
	(. more :resume kept)
	(list knock opened (if (find +said_won (ws_rolled try 600 +double_1)) :t) (if (find +said_won (ws_rolled more 600 +double_1)) :t))))
(assert-list-eq "the levels of a stack have gates, and each its key" '() (reduce (lambda (out made)
		(defq board (first made) gates (list) keys (list))
		(each (# (if (>= %0 +side_gate_a) (if (find %0 gates) :nil (push gates %0)))) (elem-get board +board_walls))
		(each (# (if (= (first %0) +trick_key) (push keys (wall-gate (elem-get %0 +item_way))))) (elem-get board +board_items))
		(if (some (# (not (find %0 keys))) gates) (push out (list gates keys)))
		out)
	(cat (ws-stack 1) (ws-stack 4)) (list)))
(assert-true "all but the first stack have one from the first level" (every (# (some (# (>= %0 +side_gate_a)) (elem-get (first %0) +board_walls))) (ws-stack 1)))
(assert-list-eq "the bot has what it switches onto before it goes on" (map (lambda (&ignore) :t) *feels*)
	(map (lambda (feel)
			(defq board (ws-board 5 2 6 4 (list (board-item +trick_key 5 +side_dark 0)) 0 (list 2 +go_east (wall-gate 0)) (list 7 +go_east +side_both)))
			(bot-play board feel (list +go_west +go_flip +go_north +go_east +go_east +go_east +go_east) +double_1)) *feels*))

;a winning try is never said to be lost: asked at every state of play it
;goes through, as the app asks at any, a weak wall just broken and not gone
;through yet among them
(defun ws-lost (board route)
	(defq try (Roll board (first *feels*)) bot (Bot board try route +double_1) out :nil was "" lost (list))
	(until out
		(bind '(x z) (. bot :lean))
		(setq out (. bot :on (. try :step +roll_dt x z) +roll_dt))
		(when (and (not out) (not (. try :aloft?)) (<= (max (. try :running +trick_speed) (. try :running +trick_heavy)) +double_0)
				(nql was (defq state (str (defq play (. try :play))))))
			(setq was state)
			(if (board-lost? board play (. try :had?)) (push lost state))))
	(if (eql out :t) lost out))
(defq ws_cracked (ws-board 5 1 0 4 (list (board-item +trick_heavy 1 +side_light :nil 1)) 0 (list 2 +go_east (bit-mask +side_both +side_weak)) (list 1 +go_west +side_dark)))
(assert-list-eq "a wall broken and not yet gone through is no try lost" '() (ws-lost ws_cracked (first (board-solve ws_cracked (board-start ws_cracked)))))
(assert-list-eq "nor is any state of a stack's ways through" '() (reduce (lambda (out made) (task-slice) (cat out (ws-lost (first made) (first (second made))))) (ws-stack 2) (list)))

;what is under the ball when a try is kept is as it was when gone on with:
;a pad not come to the middle of is still to be had, one that was is not
;had again; and one that takes a switch is not taken as had twice
(assert-list-eq "a pad is had once, kept before it or after" '((1 1) (1 1)) (map (lambda (far)
		(defq board (ws-board 5 1 0 4 (list (board-item +trick_drain 2 +side_light)) 2) try (Roll board (first *feels*)) more (Roll board (first *feels*)) n 0)
		(until (>= (first (. try :place)) far) (. try :step +roll_dt +double_1 +double_0))
		(. more :resume (. try :kept))
		(map (lambda (roll) (times 600 (. roll :step +roll_dt +double_1/4 +double_0)) (elem-get (. roll :play) +play_flips)) (list try more)))
	(map (const n2d) '(2.1 2.7))))
(defq ws_drained (ws-board 5 1 0 4 (list (board-item +trick_drain 1 +side_light) (board-item +trick_trap 2 +side_light)) 2))
(assert-true "a switch gone is not counted twice" (nor (board-lost? ws_drained (nums 1 +side_light 0 0 1 0) :t) (board-lost? ws_drained (nums 1 +side_light 0 0 1 0))))
(assert-true "with none left it is lost" (board-lost? ws_drained (nums 1 +side_light 0 0 0 0) :t))

;most of the levels whose switches run out can't be done with no pad that
;fills them
(assert-true "a plus must be gone for" (>= (length (filter (lambda (made)
		(defq bare (cat (first made)))
		(elem-set bare +board_items (filter (# (/= (first %0) +trick_fill)) (elem-get bare +board_items)))
		(not (first (board-solve bare (board-start bare)))))
	(cat (slice (ws-stack 0) +board_hard -1) (slice (ws-stack 2) +board_hard -1)))) (- +board_levels +board_hard)))

;a help is earned once, however often its pad is come to and by a try after
;this one, and is nothing to a way through
(defq ws_help (ws-board 5 1 0 4 (list (board-item +trick_help 2 +side_light)) 0))
(assert-list-eq "a help is had once, tries after it too" '(1 0 0) (progn
	(defq helped (list) over (lambda (try)
		(length (filter (# (= %0 +said_helped)) (cat (ws_rolled try 300 +double_1/2) (ws_rolled try 600 (neg +double_1/2)))))))
	(defq try (Roll ws_help (first *feels*) helped) one (over try) two (over try))
	(list one two (over (Roll ws_help (first *feels*) (get :helped try))))))
(assert-eq "a help is nothing to a way through" "EEEE" (ws-steps ws_help))
(assert-true "a help in every level but the first of all" (every (lambda (grade)
		(every (lambda (made) (some (# (= (first %0) +trick_help)) (elem-get (first made) +board_items))) (if (= grade 0) (rest (ws-stack grade)) (ws-stack grade))))
	'(0 2)))

;a way from a cell whose pad is still to be had begins with having it, and
;the bot does: it went off with no speed, and into the pit
(defq ws_edge (ws-board 6 1 0 5 (list (board-item +trick_speed 1 +side_light :nil 1) (board-item +trick_gap 3 +side_both)) 0) ws_on (nums 1 +side_light 0 0 0 0))
(assert-list-eq "a pad had first" (list +go_here +go_east +go_east +go_east) (board-left ws_edge ws_on))
(assert-true "and the leap made" (progn
	(defq try (Roll ws_edge (first *feels*)) out :nil)
	(. try :resume '(1100 500 1 0 0 0 0 0))
	(defq bot (Bot ws_edge try (board-left ws_edge (. try :play)) +double_0))
	(until out (bind '(x z) (. bot :lean)) (setq out (. bot :on (. try :step +roll_dt x z) +roll_dt)))
	(eql out :t)))

;a cracked wall goes wherever along it a ball that is heavy is against it:
;off to a side of its middle it stood, and the use was gone
(defq ws_cracked_wide (ws-board 3 2 4 0 (list) 0 (list 4 +go_north (bit-mask +side_both +side_weak))))
(assert-list-eq "a cracked wall breaks all along" '(:t :t :t :t :t) (map (lambda (x)
		(defq try (Roll ws_cracked_wide (first *feels*)))
		(. try :resume (list x 1500 1 0 1 0 0 0))
		(. try :use +trick_heavy)
		(defq out :nil)
		(times 300 (if (find +said_broke (. try :step +roll_dt +double_0 +double_-1)) (setq out :t)))
		(and out (= (. try :cell) 1)))
	'(1290 1350 1500 1650 1710)))
(assert-true "however long the weight has been on" (progn
	(defq try (Roll ws_cracked_wide (first *feels*)) out (list))
	(. try :resume '(1500 1500 1 0 1 0 0 0))
	(. try :use +trick_heavy)
	(times 3600 (. try :step +roll_dt +double_0 +double_0))
	(defq still (elem-get (. try :play) (play-power +trick_heavy)))
	(times 300 (setq out (cat out (. try :step +roll_dt +double_0 +double_-1))))
	(and (= still 1) (find +said_broke out))))
;a way against the arrows of a pad, and one round with none
(defq ws_wind (list (board-item +trick_wind 1 +side_light +go_west))
	ws_against (ws-board 3 1 0 2 ws_wind 0) ws_round (ws-board 3 2 0 2 ws_wind 0))
(assert-eq "steps against a wind are counted, on to it and off" 2 (elem-get (board-solve ws_against (board-start ws_against)) +solved_against))
(assert-list-eq "it is gone against one if that is all there is" (list +go_east +go_east)
	(elem-get (board-solve ws_against (board-start ws_against) +seek_alone) +solved_route))
(assert-eq "none is gone against one if it need not be" :nil (elem-get (board-solve ws_against (board-start ws_against) (+ +seek_with +seek_alone)) +solved_route))
(assert-list-eq "the way round is, by a switch" (list +go_flip +go_east +go_east) (board-left ws_against (board-start ws_against)))
(assert-list-eq "and with none" (list +go_south +go_east +go_east +go_north)
	(elem-get (board-solve ws_round (board-start ws_round) (+ +seek_with +seek_alone)) +solved_route))
(assert-true "no level's own way goes against one" (every (# (= (elem-get (second %0) +solved_against) 0)) (cat (board-stack "first light 4" 1) (board-stack "first light" 2))))
;a jump that sends back is there both ways, each to where the other is, and
;the two are of a colour
(import "apps/demos/worlds/look.inc")
(defq ws_pairs 0 ws_singles 0 ws_wrong 0)
(each (lambda ((board &rest &ignore)) (task-slice)
		(defq on (board-on board) colours (look-jumps (elem-get board +board_items)))
		(each (lambda (item colour)
				(when (and colour (/= (elem-get item +item_to) (elem-get item +item_cell)))
					(defq back (elem-get on (elem-get item +item_to)))
					(cond
						((not back) (++ ws_singles))
						((and (= (first back) +trick_jump) (= (elem-get back +item_to) (elem-get item +item_cell)) (= (elem-get back +item_there) (elem-get item +item_world))
								(eql colour (elem-get colours (find back (elem-get board +board_items))))) (++ ws_pairs))
						((++ ws_wrong)))))
			(elem-get board +board_items) colours))
	(cat (board-stack "first light" 2) (board-stack "albert" 3)))
(assert-list-eq "jumps of one way and of two, none to any other thing" (list :t :t 0) (list (> ws_pairs 0) (> ws_singles 0) ws_wrong))
;what goes over a thing from an eye is on the line from it to there
(assert-list-eq "a hair nearer the eye, along the way it is seen" (list 1000 :t 5000) (progn
	(defq m (look-nearer (look-model +double_1 +double_1 +double_5) (doubles +double_1 (const (n2d 4000)) +double_5)))
	(list (n2i (* (elem-get m 3) (const (n2d 1000)))) (< +double_2 (elem-get m 7) +double_4) (n2i (* (elem-get m 11) (const (n2d 1000)))))))
