;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a player of Worlds that is no person: it tilts the board to roll the ball,
; ./roll.inc, along the way ./solve.inc found, by what a player has and no
; more, the tilt, the switch and the use of a power, and at a corner now and
; then runs on into the wall, as a person does. It plays when no one
; does, the app's full auto; and the suite has it play every level of a
; stack in every feel, which shows that a way found on paper is one a ball
; can go.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./roll.inc")
(import "./solve.inc")
(import "lib/math/random.inc")

;module
(env-push)

(defq ;how near the middle of a cell is on it, if nothing there is to be had
	;yet, how hard it steers, and the seconds it may be at one step
	;before it has failed
	+bot_near (n2d 0.09) +bot_hard (n2d 6) +bot_slow (n2d 4) +bot_patience (n2d 20)
	;or stood still, slower than this, short of the cell it rolls to: it is
	;off its way, a wall between, as when it slid too far
	+bot_still (n2d 0.05) +bot_stuck +double_3
	;how many times in a level it may ask for another way, (bot-play)
	+bot_asks 3
	;seconds on a cell that will do as the middle of it
	+bot_settled +double_3
	;how near is there at a run, and too near to have a way to it
	+bot_passed (n2d 0.3) +bot_there (n2d 0.001)
	;how far past the middle of a cell it steers to run on into the wall,
	;and how far is come to it
	+bot_into +double_1/2 +bot_touch (n2d 0.2)
	;how long a crusher or a laser is to let it by yet for it to go in,
	;seconds, more than it takes to be so far past its middle, and never
	;more than the most, as they are open for little longer
	;how far off the middle of a crusher or a laser neither touches it
	+bot_edge (n2d 0.4)
	+bot_through (n2d 0.4) +bot_past +double_1/2 +bot_through_most +double_2
	;how much of the fastest it may be stopped from it goes at
	+bot_sure (n2d 0.85)
	;and how hot it may be, of melted, to go into a furnace
	+bot_warm (n2d 0.15))

(defun bot-into (at step far)
	; (bot-into at step far) -> place
	;so far on from a place the way of a step
	(bind '(x z) (elem-get '((0 -1) (1 0) (0 1) (-1 0)) step))
	(doubles (+ (first at) (* far (n2d x))) (second at) (+ (third at) (* far (n2d z)))))

(defun bot-cells (board play route rough)
	; (bot-cells board play route rough) -> ((step aim leap cell knock) ...)
	;the steps of a way from a state of play, the cell each rolls to, is it
	;over a gap, :t by speed, or the way it is thrown, the cell it ends on, and does it run on into the wall: one
	;of rough, 0 none to 1 all, of those to a corner with a wall ahead that
	;stays there, and nothing on it
	(defq w (first board) cell (first play) world (second play) on (board-on board))
	(map (lambda (step)
			(defq leap :nil)
			(cond
				((= step +go_flip) (setq world (world-other world)))
				((/= step +go_here) (setq cell (cell-by w step cell))))
			(defq item (elem-get on cell) aim cell)
			(and item (< step +go_flip) (= (first item) +trick_gap)
				(setq leap (if (eql step (play-throws? w on (cell-by w (way-back step) cell) world)) step :t) cell (cell-by w step cell) aim cell item (elem-get on cell)))
			(and item (item-is? item +trait_sends) (bits? (elem-get item +item_world) world)
				(setq cell (elem-get item +item_to) world (elem-get item +item_there)))
			(defq turn (if (< (inc (!)) (length route)) (elem-get route (inc (!))) step))
			(list step aim leap cell (and (nor item leap (>= step +go_flip) (>= turn +go_flip) (= turn step))
				(wall-stops? (elem-get board +board_walls) cell step world)
				(= 0 (logand (wall-at (elem-get board +board_walls) cell step) +side_opens))
				(< (rnd-unit) rough))))
		route))

(defun bot-lean (try to fast way more down)
	; (bot-lean try to fast way more down) -> (lean_x lean_z)
	;the tilt that takes the ball to a place, slower as it nears where it
	;stops, so many cells more past there, or as fast as it goes along a way,
	;held to the middle of it, and against the water it is in, or the slope.
	;It goes no faster than a tilt the other way will stop it from in what
	;there is to go, on this floor and as heavy as it is, less so many cells
	;down a chute, where a tilt holds it to half of its most and no less
	(bind '((east south) (down_x down_z)) (list (. try :taken) (. try :slid)))
	(setq east (+ east down_x) south (+ south down_z))
	(defq pull (. try :pull) place (. try :place) vel (. try :vel) top (. try :top) dx (- (first to) (first place)) dz (- (third to) (third place))
		far (max (vec-length (doubles dx dz)) +bot_there) slow (* +bot_slow (min +double_1 (. try :weigh +weigh_quick))) left (+ far (n2d more)) speed (min top (* left slow)
			(max (if (> down +double_0) (* top +double_1/2) +double_0) (* +bot_sure (sqrt (* +double_2 pull (max +bot_there (- left down)))))))
		wx (* speed (/ dx far)) wz (* speed (/ dz far)))
	(when fast
		(if (or (= way +go_north) (= way +go_south))
			(setq wx (* dx +bot_slow) wz (* top (n2d (if (= way +go_south) 8 -8))))
			(setq wz (* dz +bot_slow) wx (* top (n2d (if (= way +go_east) 8 -8))))))
	(defq lean_x (- (/ (+ wx (/ (* (- wx (first vel)) +bot_hard) +double_2)) top) (/ east pull)) lean_z (- (/ (+ wz (/ (* (- wz (third vel)) +bot_hard) +double_2)) top) (/ south pull)))
	;on a slope what holds it against that comes first, and what is left of
	;a tilt takes it on
	(when (defq slope (. try :slope))
		(defq across (odd? (first slope)) first_of (max +double_-1 (min +double_1 (if across lean_x lean_z)))
			left (sqrt (- +double_1 (* first_of first_of))) onward (max (neg left) (min left (if across lean_z lean_x))))
		(setq lean_x (if across first_of onward) lean_z (if across onward first_of)))
	(list lean_x lean_z))

(defclass Bot (board try route &optional rough) :nil
	; (Bot board try route [rough]) -> bot
	;what plays a try on from where it is along a way from there, so rough,
	;0 to 1, (bot-cells), 0 if not said
	(def this :board board :try try :steps (bot-cells board (. try :play) route (ifn rough +double_0)) :i 0 :since +double_0 :still +double_0
		;has it begun the use of a step's power, and a switch been made
		:ran :nil :pushed :nil :switched :nil
		;the step it has gone for a crusher or a laser in, -1 none
		:goes -1)

	(defmethod :lean ()
		; (. bot :lean) -> (lean_x lean_z)
		;the tilt it wants now, its switch or its use of a power made
		(raise :board :try :steps :i)
		(bind '(step aim leap & knock) (elem-get steps i))
		(defq to (roll-at (first board) aim) run (. this :run?))
		;a crusher or a laser next is waited for, where it is
		(cond
			((. this :waits?) (setq to (roll-at (first board) (. this :waits_on)) run :nil knock :nil))
			((and (< step +go_flip) (. this :timed? aim)) (set this :goes i)))
		(if knock (setq to (bot-into to step +bot_into)))
		(cond
			;a switch, held where it is till there is one to be had
			((= step +go_flip)
				(unless (get :switched this) (. this :weigh step))
				(and (not (get :switched this)) (. try :switch) (set this :switched :t))
				(bot-lean try to :nil step 0 +double_0))
			(:t ;one use to a leap, begun with its run
				(and (eql run :t) (not (get :ran this)) (set this :ran (. try :use +trick_speed)))
				(and (/= step +go_here) (not (get :pushed this)) (= (cell-by (first board) step (. try :cell)) aim)
					(. this :weigh step) (bits? (wall-at (elem-get board +board_walls) (. try :cell) step) +side_weak)
					(set this :pushed :t))
				(defq more (if (. this :waits?) 0 (. this :on_by)))
				(bot-lean try to run step more (. this :down more)))))

	(defmethod :weigh (step)
		; (. bot :weigh step) -> :nil | :t
		;the ball made heavier or lighter if a step from its cell is to have it
		;so, (play-wants)
		(raise :board :try)
		(if (defq trick (play-wants board (get :on try) (elem-set (cat (get :play try)) +play_cell (. try :cell)) step)) (. try :use trick)))

	(defmethod :timed? (cell)
		; (. bot :timed? cell) -> :nil | trick
		;is there a crusher or a laser ahead, on a cell of the world the ball
		;is in, or on the one it is no more than over the edge of
		(raise :try)
		(and (or (/= cell (. try :cell)) (. this :edge? cell)) (play-timed? (get :on try) cell (. try :world))))

	(defmethod :edge? (cell)
		; (. bot :edge? cell) -> :nil | :t
		;has it slid just over the edge of a cell it rolls to and has not gone
		;for, where nothing there touches it yet
		(raise :board :try :steps :i)
		(bind '(step aim leap &ignore) (elem-get steps i))
		(and (= cell aim (. try :cell)) (not leap) (< step +go_flip) (/= (get :goes this) i)
			(> (roll-far (roll-at (first board) cell) (. try :place)) +bot_edge)))

	(defmethod :waits_on ()
		; (. bot :waits_on) -> cell
		;the cell it waits on the middle of: its own, or the last if it is
		;over the edge of the next
		(raise :board :try :steps :i)
		(defq cell (. try :cell))
		(if (. this :edge? cell) (cell-by (first board) (logand (+ (first (elem-get steps i)) 2) 3) cell) cell))

	(defmethod :needs (cell)
		; (. bot :needs cell) -> seconds
		;how long it takes to be through a crusher or a laser on a cell, as
		;fast as it goes now and as hard as it is pulled, with the water it
		;is in, and from a stand again if it turns there
		(raise :board :try)
		(defq vel (. try :vel) far (nums-sub (roll-at (first board) cell) (. try :place)) long (max +bot_there (vec-length far))
			fast (/ (vec-dot vel far) long) to_go (+ long +bot_past))
		(bind '(east south) (. try :taken))
		(defq pull (max +double_1/2 (+ (* (. try :pull) +bot_sure) (/ (vec-dot (doubles east +double_0 south) far) long)))
			turns (if (= (. this :on_by) 0) (sqrt (/ (const (* +double_2 +bot_past)) pull)) +double_0))
		(min +bot_through_most (+ +bot_through turns (max (/ to_go (. try :top)) (/ (- (sqrt (+ (* fast fast) (* +double_2 pull to_go))) fast) pull)))))

	(defmethod :waits? ()
		; (. bot :waits?) -> :t | :nil
		;is the cell of its step one that would have it before it is through
		;it, or is it to cool before it goes into a furnace. Once it goes for a
		;crusher or a laser it goes: to turn back is to be in it as it shuts
		(raise :try :steps :i)
		(bind '(step aim &ignore) (elem-get steps i))
		(defq on (get :on try) world (. try :world))
		(and (< step +go_flip)
			(or (and (defq trick (. this :timed? aim)) (/= (get :goes this) i) (< (timed-left trick aim (get :clock try)) (. this :needs aim)))
				(and (> (. try :heat) +bot_warm) (trick-at? +trick_furnace on aim world) (not (trick-at? +trick_furnace on (. try :cell) world))))))

	(defmethod :on_by ()
		; (. bot :on_by) -> num
		;how many steps on it goes straight on with no stop, each to the next
		;cell the same way, none over a gap nor sent on by a jump
		(raise :steps :i)
		(bind '(step aim leap cell &ignore) (elem-get steps i))
		(defq n 0)
		(while (and (= cell aim) (< (+ i n 1) (length steps))
				(= step (first (defq next (elem-get steps (+ i n 1))))) (not (third next)) (not (. this :timed? (second next))))
			(setq n (inc n) aim (second next) cell (elem-get next 3)))
		n)

	(defmethod :down (more)
		; (. bot :down more) -> cells
		;how much of the way to where it stops, so many steps past the next
		;cell, is down a chute
		(raise :board :try :steps :i)
		(defq on (get :on try) world (. try :world) step (first (elem-get steps i)) from (. try :cell)
			down? (# (and (trick-at? +trick_chute on %0 world) (= (elem-get (elem-get on %0) +item_way) step)))
			out (if (and (down? from) (/= from (second (elem-get steps i)))) +double_1/2 +double_0))
		(each! (lambda ((& aim &ignore)) (if (down? aim) (setq out (+ out +double_1)))) (list steps) i (+ i more 1))
		out)

	(defmethod :run? ()
		; (. bot :run?) -> :nil | :t | way
		;is its step a leap, or the run at one, by speed or thrown
		(raise :steps :i)
		(bind '(step & leap &ignore) (elem-get steps i))
		(or leap (and (< (inc i) (length steps)) (defq next (elem-get steps (inc i)) by (third next)) (= (first next) step) by)))

	(defmethod :on (said dt)
		; (. bot :on said dt) -> :nil | :t | (step said)
		;dt seconds gone, what came to be in them: :t the ball is in the
		;hole, or the step it failed at and the end that came to, if any
		(raise :board :try :steps :i)
		(bind '(step aim & cell knock) (elem-get steps i))
		(defq waits (. this :waits?) since (+ (get :since this) (if waits +double_0 dt)) to (roll-at (first board) aim) run (. this :run?) by (> (. this :on_by) 0) jumped (find +said_jumped said))
		(set this :since since :still (if (or waits (= step +go_flip) (= step +go_here) (= (. try :cell) aim) (> (vec-length (. try :vel)) +bot_still)) +double_0 (+ (get :still this) dt)))
		(cond
			((find +said_won said) :t)
			((find +said_lost said) (list i +said_lost))
			((or (> since +bot_patience) (> (get :still this) +bot_stuck)) (list i :nil))
			;there, or sent on from it by a jump
			((if (= step +go_flip)
					;what is under it there had, if it is to be
					(and (get :switched this) (or (not (. try :due?)) (> since +bot_settled)))
					(or (and (. try :thrown?) (= (. try :cell) aim))
						(and (< (roll-far (. try :place) (if knock (bot-into to step +bot_into) to))
								(if knock (const (- +bot_into +bot_touch)) (if (or run by (play-timed? (get :on try) aim (. try :world))) +bot_passed +bot_near)))
							(or run (not (. try :due?))))
						;or on its cell a while, a wind keeping it from the middle, but
						;not if it is only slow to what is there, as out of glue
						(and (not run) (= (. try :cell) aim) (> since +bot_settled) (not (. try :due?))) (and (/= cell aim) jumped)))
				(unless (and (/= cell aim) (not jumped) (/= (. try :cell) cell))
					(if (third (elem-get steps i)) (set this :ran :nil))
					(set this :pushed :nil :switched :nil :i (min (inc i) (dec (length steps))) :since +double_0))
				:nil)))
	)

(defun bot-off (try)
	; (bot-off try) -> (lean_x lean_z)
	;the tilt that takes a ball on the lip of a pit back off it, for a bot
	;that has lost its way there
	(defq at (. try :place) mid (roll-at (first (get :board try)) (. try :cell)) dx (- (first at) (first mid)) dz (- (third at) (third mid)))
	(if (> (abs dx) (abs dz)) (list (if (> dx +double_0) +double_1 +double_-1) +double_0)
		(list +double_0 (if (> dz +double_0) +double_1 +double_-1))))

(defun bot-play (board feel route &optional rough)
	; (bot-play board feel route [rough]) -> :t | (step said)
	;a level played along a way from its start, so rough, (Bot), :t if the
	;ball ends in its hole, else where it failed. Off its way, as when it
	;slid by a turn in the wet, it is given another from where it is, a few
	;times, as the app does
	(defq try (Roll board feel) bot (Bot board try route rough) out :nil asks +bot_asks)
	(until out
		(bind '(x z) (. bot :lean))
		(when (setq out (. bot :on (. try :step +roll_dt x z) +roll_dt))
			(when (and (list? out) (not (second out)) (> asks 0))
				(defq said '())
				(while (and (. try :lip?) (not (find +said_lost said)))
					(bind '(x z) (bot-off try))
					(setq said (. try :step +roll_dt x z)))
				(cond
					((find +said_lost said) (setq out (list (first out) +said_lost)))
					((defq left (board-left (. try :board_left) (. try :play) (. try :had?)))
						(setq bot (Bot board try left rough) out :nil asks (dec asks)))))))
	out)

;module
(export-classes '(Bot))
(export-symbols '(bot-play bot-cells bot-off))
(env-pop)
