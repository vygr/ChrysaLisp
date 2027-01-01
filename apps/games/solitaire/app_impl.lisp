(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/table/play.inc")
(import "lib/task/away.inc")
(import "./match.inc")
(import "./solve_names.inc")
(import "./board.inc")

(enums +event +event_size
	(enum which solve))

;the mailbox of its own: what a solver says
(enums +select +select_size
	(enum solver))

;how long a solver is waited for, and what is said of what came of it, by +solved
(defq +solve_patience (* 60 +second)
	+solve_says ''("" "It can not be solved from here" "No way to solve it was found" "Solving" "No answer"))

(table-window "Solitaire" :nil
	((ui-tool-bar *solve* () (ui-buttons (+sym_full_auto) +event_solve)))
	((ui-label _ (:text "Board" :font :font_body :row_start :t))
		(. (ui-spinner *which* (:value (inc +peg_first) :minimum 1 :maximum (length *peg_boards*))) :connect +event_which)))
(ui-tool-tips *solve* '("auto play"))

(defclass Solitaire () (Table-game "Solitaire" 101)
	; (Solitaire) -> game
	;a game of one
	(def this :mboxes (- +select_size +select_solver) :asked :nil :found +solved_way :asked_till 0 :solve_bar *solve* :sides :nil :seats (list +seat_white +seat_over)
		:ended_texts '("" "" "" "No jump left" "Solved" "Solved, and where it began"))

	(defmethod :board ()
		; (. game :board) -> board
		(def *which* :value (inc (get :which match)))
		(.-> *which* :layout :dirty_all)
		;how big a marble is to the pointer
		(defq ball (elem-get (elem-get *peg_boards* (get :which match)) +peg_ball))
		(def this :man_half ball :man_highs (list (n2i (* ball (const (+ 1d +ball_up))))))
		(Peg-board (get :which match)))

	(defmethod :stuffs (num)
		; (. game :stuffs num) -> :nil | (name ...)
		;a clear marble is not seen on a dark board from above, so the first set has red ones by its onyx, and
		;not white, as its hollows are
		(if (= num 0) '(:red_enamel :gold :gold :onyx :gold :gold)))

	(defmethod :open ()
		; (. game :open)
		(setq match (Match)))

	(defmethod :stands (ended black)
		; (. game :stands +ended :t|:nil) -> str
		(defq left (. match :left))
		(cat (elem-get (elem-get *peg_boards* (get :which match)) +peg_name) "  |  " (str left) (if (= left 1) " marble" " marbles") " left"
			(if (= ended +ended_not) "" (cat "  |  " (elem-get (get :ended_texts this) ended)))
			(if (and (eql (get :asked this) (. this :place)) (nql (defq says (elem-get +solve_says (. this :solver))) "")) (cat "  |  " says) "")))

	(defmethod :place ()
		; (. game :place) -> str
		;the board and all that is on it, where the game is looked at
		(str (get :which match) " " (get :mind match)))

	(defmethod :solver ()
		; (. game :solver) -> +solved
		;how it is with the last solver asked, +solved
		(if (and (= (get :found this) +solved_asked) (> (pii-time) (get :asked_till this))) +solved_lost (get :found this)))

	(defmethod :solve ()
		; (. game :solve)
		;the way from here to one marble looked for, by a task of its own and told to a new mailbox, so that what
		;was asked before is not heard. Or, if it plays itself or is at that already, it stops
		(defq busy (or auto (and (eql (get :asked this) (. this :place)) (= (. this :solver) +solved_asked))))
		(table-auto :nil)
		(elem-set select +select_solver (mail-mbox))
		(def this :asked :nil)
		(unless (or busy (empty? (get :legal match)))
			(def this :asked (. this :place) :found +solved_asked :asked_till (+ (pii-time) +solve_patience))
			(. this :solving :t)
			(task-away (cat *app_root* "solve.inc") `(peg-solve ,(get :which match) ,(get :mind match)) (elem-get select +select_solver))))

	(defmethod :mail (idx msg)
		; (. game :mail idx msg)
		;what was found, if the game is still where it was asked of: the jumps are put in the game after this
		;place, and it plays itself from here
		(. this :solving :nil)
		(when (eql (get :asked this) (. this :place))
			(bind '(known way) (ifn (away-value msg) (list +solved_lost '())))
			(def this :found known)
			(when (nempty? way)
				(defq at (get :at match))
				(each (# (. match :play %0)) way)
				(. match :show at)
				(setq picked :nil made :nil timed_at :nil)
				(table-put)
				(table-auto :t)
				(. this :solving :t))))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		(cond
			((= id +event_solve) (. this :solve) :t)
			((= id +event_which)
				;another board, and a new game on it
				(def match :opens (dec (get :value *which*)))
				(. match :start (get :opens match) (list))
				(table-board-on)
				(table-new)
				:t))))

(defun main ()
	(table-main (Solitaire)))
