;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A game of one at a table that can solve itself: from wherever it is a way is
; looked for, by a task of its own, and then it plays that. The game says what
; is to be solved, (:solver), by a form its own ./solve.inc knows, and, if that gives
; more than the moves, what is said of it, (:answer).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/away.inc")
(import "./play_match.inc")

;how long a way is waited for, and what is said if none came
(defq +solve_patience (* 60 +second) +solve_none "No answer")

(defmacro ui-solve-bar ()
	; (ui-solve-bar)
	;its button, *solve*, one of the tools of its window, (table-window)
	(static-qq (ui-tool-bar *solve* () (ui-buttons (+sym_full_auto) +event_solve))))

(defclass Table-solves (name version) (Table-game name version)
	; (Table-solves name version) -> game
	;where the way was last asked for from, till when that is waited for, and what is said of what came of it.
	;Its one mailbox is the solver's
	(def this :mboxes 1 :sides :nil :seats (list +seat_white +seat_over) :asked :nil :asked_till 0 :said "")

	(defmethod :solver ()
		; (. game :solver) -> :nil | form
		;what finds the way from where the match is, (move ...), :nil if there is nothing to solve. All there is to know
		;of the place is in it: two that print the same are one
		:nil)

	(defmethod :answer (value)
		; (. game :answer value) -> (str (move ...))
		;what is said of what the solver gave, :nil if that is nothing, and the way
		(list (if value "" +solve_none) (ifn value '())))

	(defmethod :asked_here? ()
		; (. game :asked_here?) -> :t | :nil
		;is the match still where the way was asked for from
		(and (get :asked this) (eql (get :asked this) (str (. this :solver)))))

	(defmethod :looking? ()
		; (. game :looking?) -> :t | :nil
		(and (. this :asked_here?) (< (pii-time) (get :asked_till this))))

	(defmethod :looked ()
		; (. game :looked) -> str
		;how that is, for the end of what it says of itself, (:stands)
		(defq said (cond ((. this :looking?) "Solving") ((. this :asked_here?) (get :said this)) ("")))
		(if (eql said "") "" (cat "  |  " said)))

	(defmethod :solving (on)
		; (. game :solving :t|:nil)
		;its button, lit while it looks for a way and plays it
		(def (. (first (. *solve* :children)) :dirty) :highlighted on))

	(defmethod :solve ()
		; (. game :solve)
		;the way from here looked for, and told to a new mailbox, so that what was asked before is not heard. Or, if it
		;plays itself or is at that already, it stops
		(defq busy (or auto (. this :looking?)) form (. this :solver))
		(table-auto :nil)
		(elem-set select +select_size (mail-mbox))
		(def this :asked :nil)
		(unless (or busy (not form))
			(def this :asked (str form) :said +solve_none :asked_till (+ (pii-time) +solve_patience))
			(. this :solving :t)
			(task-away (cat *app_root* "solve.inc") form (elem-get select +select_size))))

	(defmethod :mail (idx msg)
		; (. game :mail idx msg)
		;what was found, if the match is still where it was asked for from: the moves are put in it after this place, and
		;it plays itself from here, till there is a move of the player's
		(. this :solving :nil)
		(when (. this :asked_here?)
			(bind '(said way) (. this :answer (away-value msg)))
			(def this :said said :asked_till 0)
			(when (nempty? way)
				(defq at (get :at match))
				(each (# (. match :play %0)) way)
				;and what it was timed by is no more of it
				(setq timed_at :nil)
				(table-show at)
				(table-auto :t)
				(. this :solving :t))))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		(when (= id +event_solve)
			(. this :solve)
			:t)))
