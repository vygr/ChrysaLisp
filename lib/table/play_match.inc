;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A match as it is played at a table: the men as they go, a game begun, gone
; through, taken back and made again, who plays each side and when the machine
; does, and what is said of it all. All of it is of the app's vars, ./vars.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/scalar.inc")
(import "././math/vector.inc")
(import "././gpu/app_view.inc")
(import "./light.inc")
(import "./eye.inc")
(import "./game.inc")

(defun table-glide-place (go now)
	; (table-glide-place go time) -> (place part)
	;where a man on his way is, and how much of it he has gone. One that slides is off the board by a little as
	;he goes, one who leaps more, at each of his leaps if he comes down between, and one that goes over the others
	;is up at once and down at the last
	(enum-bind +go go from to began takes high over between)
	(defq part (max 0d (min 1d (/ (n2d (- now began)) (n2d takes)))) stops (cat (list from) between (list to))
		gone (* part (n2d (dec (length stops)))) leap (min (n2i gone) (length between)) from (elem-get stops leap) to (elem-get stops (inc leap))
		k (ease-unit (- gone (n2d leap))) off (- (* 2d k) 1d))
	(list (if over (. board :over from to part high) (nums-add (nums-add (nums-scale from (- 1d k)) (nums-scale to k)) (doubles 0d (* high (- 1d (* off off))) 0d))) part))

(defun table-lay-men ()
	; (table-lay-men)
	;all the men as they stand, the marks, and the hands of the clock
	(. board :clear)
	;no two are cut from the same of what they are of, and each is from the same wherever he goes
	(each (lambda (stand)
			(when stand
				(enum-bind +stand stand man place)
				(. board :man (dec (logand man +man_kind)) (bits? man +man_black) place (!))))
		stands)
	;nothing is marked but while a man is picked, to show where he may go
	(when picked
		(. board :show +part_picked (table-square-place picked) :t)
		(each (# (defq to (table-move-to %0))
				(. board :show (if (= (. match :man to) 0) +part_may +part_take) (table-square-place to) (/= (. match :man to) 0)))
			(filter (# (= (table-move-from %0) picked)) (get :legal match))))
	(. (. board :clock (setq clock_shows (table-used)) clock_moved (. match :black?)) :send))

(defun table-lay ()
	; (table-lay)
	;all that moves, men if the game does not say what, (:lay)
	(unless (. game :lay) (table-lay-men)))

(defun table-put-men ()
	; (table-put-men)
	;all the men where they are now, those that go somewhere on their way
	(defq now (pii-time))
	(when glide
		(setq glide (filter (lambda (go)
				(bind '(place part) (table-glide-place go now))
				(enum-bind +go go own man to)
				;he is what he was till he is there, a pawn that is to be another man
				(elem-set stands own (if (< part 1d) (list (elem-get (elem-get stands own) +stand_man) place) (list man to)))
				(< part 1d)) glide))
		(if (empty? glide) (setq glide :nil)))
	(table-lay))

(defun table-put ()
	; (table-put)
	;all that moves where it is now, and what is to be done after it, once it is there
	(unless (. game :put) (table-put-men))
	(cond
		(glide (table-stir))
		((nempty? after) (defq next (first after)) (setq after (rest after)) (next))
		(:t (table-settle))))

(defun table-go-men ()
	; (table-go-men)
	;the game is at another place: each man who is to be somewhere else than he is seen goes there from that,
	;whatever has changed, a move, one taken back, or all of a game. Who is taken goes to his rank behind the
	;board, over the others, and comes from there so
	(defq now (pii-time) men (. match :men) was stands goes (list) still (list))
	(setq stands (map! (lambda () :nil) (list) 0 +squares))
	(each (lambda (placed)
			(enum-bind +placed placed own man at slot)
			(defq to (if at (table-square-place at) (. board :aside (bits? man +man_black) slot)) stand (elem-get was own))
			(cond
				((and stand (defq go (some (# (and (= (elem-get %0 +go_own) own) (= (elem-get %0 +go_man) man) (eql (elem-get %0 +go_to) to) %0))
							(ifn glide '()))))
					;on his way there already
					(elem-set stands own stand)
					(push still go))
				((and stand (nql (elem-get stand +stand_place) to))
					(elem-set stands own stand)
					;one from behind the board, or from up in the air, goes over the others as well
					(defq from (elem-get stand +stand_place) over (or (not at) (> (abs (second from)) +glide_high)) leaps (if over :nil (. match :leaps own man at))
						between (map (const table-square-place) (ifn leaps '())))
					(push goes (list own man from to (if at now (+ now (get :late board))) (if over +glide_over_time (* +glide_time (inc (length between))))
						(cond (over +glide_over) (leaps +glide_leap) (+glide_high)) over between)))
				((elem-set stands own (list man to)))))
		men)
	;more than a move has in it, and they all go over, one after the other, but none lands before the last is up
	(if (> (length goes) +glide_move)
		(setq goes (map (lambda (go) (enum-bind +go go own man from to began) (list own man from to (+ began (* (!) +glide_next)) +glide_all_time +glide_over :t '())) goes)))
	(setq glide (if (nempty? (defq goes (cat still goes))) goes)))

(defun table-go ()
	; (table-go)
	;the game is at another place, and what is seen goes there
	(if timed_at (setq used (elem-get timed_at (get :at match))))
	(setq clock_moved (table-used))
	(unless (. game :go) (table-go-men))
	(table-put))

(defun table-side-by ()
	; (table-side-by) -> +by
	;who plays the side to move
	(elem-get sides (if (. match :black?) 1 0)))

(defun table-think-stop ()
	; (table-think-stop)
	(if think (. think :stop))
	(setq think_till :nil))

(defun table-auto-button ()
	; (table-auto-button) -> button
	(elem-get (. *through* :children) (const (- +event_auto +event_first))))

(defun table-auto (on)
	; (table-auto :t | :nil)
	;a game that is there made to play itself, from its start if it is at its end, or to stop
	(setq auto on auto_due (+ (pii-time) (. game :auto_time)))
	(def (. (table-auto-button) :dirty) :highlighted on)
	(unless on (. game :solving :nil)))

(defun table-move (move)
	; (table-move move)
	(table-think-stop)
	(setq after (list) picked :nil made :nil timed_at :nil)
	(table-auto :nil)
	;it is no more the game of who its names are of
	(def match :tags (pmap))
	(. match :play move)
	(table-go))

(defun table-show (at)
	; (table-show at)
	;gone to a place in the game
	(table-think-stop)
	(setq picked :nil made :nil after (list))
	(. match :show at)
	;one of others is timed again from its start
	(and (table-shown?) (= (get :at match) 0) (setq used (list 0 0)))
	;a game that plays itself goes on from there
	(setq auto_due (+ (pii-time) (. game :auto_time)))
	(table-go))

(defun table-new ()
	; (table-new)
	(table-think-stop)
	(setq picked :nil made :nil after (list) used (list 0 0) timed_at :nil)
	(table-auto :nil)
	(def match :tags (pmap))
	(. match :start (get :opens match) (list))
	(table-go))

(defun table-undo-one ()
	; (table-undo-one)
	;the move before this place taken back, as it is seen to go, and so (table-redo-one) the next made again
	(if (> (get :at match) 0) (. match :undo 1))
	(table-go))

(defun table-redo-one ()
	; (table-redo-one)
	(. match :show (length (get :moves match)))
	(. match :redo)
	(table-go))

(defun table-steps (step)
	; (table-steps lambda)
	;a move, and the machine's too if a person plays it and it is theirs to go, one after the other
	(setq after (if (and (find +by_machine sides) (= (table-side-by) +by_person)) (list step) (list)))
	(step))

(defun table-undo ()
	; (table-undo)
	;the last move of a person's taken back, and what the machine said to it
	(table-think-stop)
	(table-auto :nil)
	(setq picked :nil made :nil)
	(unless (. game :undo) (table-steps table-undo-one)))

(defun table-redo ()
	; (table-redo)
	;what was last taken back made again, as much of it as is taken back at once
	(table-think-stop)
	(table-auto :nil)
	(setq picked :nil made :nil)
	(unless (. game :redo) (table-steps table-redo-one)))

(defun table-say (ended)
	; (table-say +ended)
	;it ends by a word, and what was picked, or asked of a move, goes with it
	(unless (table-ended?)
		(table-think-stop)
		(setq picked :nil made :nil)
		(. (. match :show (length (get :moves match))) :say ended)
		(table-go)))

(defun table-click (at)
	; (table-click at) -> :t | :nil
	;a square is clicked by a person whose move it is: a man of theirs is picked, as the button goes down, or the
	;one that is goes there, as it is let go of. :nil if there is nothing in it
	(cond
		((or (table-ended?) (/= (table-side-by) +by_person)) :nil)
		((. game :pressed at) :t)
		((and picked (nempty? (defq moves (. match :to picked at))))
			;more than one way there is the game's to choose by, or it asks
			(if (defq move (. game :choose moves)) (table-move move))
			:t)
		((defq own (some (# (if (= (table-move-from %0) at) %0)) (get :legal match)))
			(setq made :nil picked (if (eql picked at) :nil at))
			(table-put)
			:t)
		(picked (setq picked :nil made :nil) (table-put) :nil)))

(defun table-think ()
	; (table-think)
	;the machine's part of a tick: it begins on a move that is its own, and makes the best it has when it is time
	(cond
		((or glide (nempty? after)))
		(auto
			(cond
				((. match :last?) (table-auto :nil))
				((and running (not (hold-up?)) (>= (pii-time) auto_due))
					(table-show (inc (get :at match))))))
		(think_till
			(. think :refresh)
			(when (and (> (get :deep think) 0) (or (> (pii-time) think_till) (. think :known?)))
				(defq best (get :best think))
				;only one of those there are
				(if (find best (get :legal match)) (table-move best) (table-think-stop))))
		((and running (. match :last?) (not (hold-up?)) (= (table-side-by) +by_machine) (not (table-ended?)))
			;what the game knows without a thought, a book's, only one of those there are
			(cond
				((and (defq move (. game :known)) (find move (get :legal match))) (table-move move))
				(:t (. think :begin (get :mind match))
					(setq think_till (+ (pii-time) (elem-get *levels* level))))))))

(defun table-run-flip ()
	; (table-run-flip)
	;the machine held, what it was thinking let go of, or let play on. A person may move, and go about in the
	;game, while it is
	(setq running (not running))
	(unless running (table-think-stop))
	(app-run-show *run* running))

(defun table-status ()
	; (table-status) -> str
	;how the game stands, its last moves, what the game calls that, and what the machine makes of it
	(defq at (get :at match) texts (get :texts match) ended (. match :ended) black (. match :black?))
	(cat
		(if running "" "Paused  |  ")
		(. game :names)
		(ifn (. game :asks) (. game :stands ended black))
		(if (every (const (# (= %0 0))) used) "" (cat "  |  " (table-used-said)))
		(if (= at 0) "" "  |  ")
		(. game :lately texts at)
		(if (. match :last?) "" (cat "  |  move " (str at) " of " (str (length texts))))
		(if (eql (defq name (. game :called)) "") "" (cat "  |  " name))
		(if (and think_till (> (get :deep think) 0)) (cat "  |  " (str (get :deep think)) " deep") "")))
