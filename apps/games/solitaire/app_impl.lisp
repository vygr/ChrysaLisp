(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/table/play.inc")
(import "lib/table/solve.inc")
(import "./match.inc")
(import "./solve_names.inc")
(import "./board.inc")

(enums +event +event_size
	(enum which))

;what is said of what came of looking for a way, by +solved
(defq +solve_says ''("" "It can not be solved from here" "No way to solve it was found"))

(table-window "Solitaire"
	:tools ((ui-solve-bar))
	:picks ((ui-label _ (:text "Board" :font :font_body :row_start :t))
		(. (ui-spinner *which* (:value (inc +peg_first) :minimum 1 :maximum (length *peg_boards*))) :connect +event_which)))
(ui-tool-tips *solve* '("auto play"))

(defclass Solitaire () (Table-solves "Solitaire" 101)
	; (Solitaire) -> game
	;a game of one
	(def this :ended_texts '("" "" "" "No jump left" "Solved" "Solved, and where it began"))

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
			(. this :looked)))

	(defmethod :solver ()
		; (. game :solver) -> :nil | form
		;of the board and all that is on it
		(if (nempty? (get :legal match)) `(peg-solve ,(get :which match) ,(get :mind match))))

	(defmethod :answer (value)
		; (. game :answer (+solved (move ...))) -> (str (move ...))
		(if value (list (elem-get +solve_says (first value)) (second value)) (.super this :answer value)))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		(cond
			((.super this :event id msg))
			((= id +event_which)
				;another board, and a new game on it
				(def match :opens (dec (get :value *which*)))
				(. match :start (get :opens match) (list))
				(table-board-on)
				(table-new)
				:t))))

(defun main ()
	(table-main (Solitaire)))
