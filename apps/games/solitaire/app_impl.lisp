(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/table/play.inc")
(import "./match.inc")
(import "./board.inc")

(enums +event +event_size
	(enum which))

(table-window "Solitaire" :nil
	((ui-label _ (:text "Board" :font :font_body))
		(. (ui-spinner *which* (:value (inc +peg_first) :minimum 1 :maximum (length *peg_boards*))) :connect +event_which)))

(defclass Solitaire () (Table-game "Solitaire" 101)
	; (Solitaire) -> game
	;a game of one
	(def this :man_highs '(23) :man_half 15d :sides :nil :seats (list +seat_white +seat_over)
		:ended_texts '("" "" "" "No jump left" "Solved" "Solved, and where it began"))

	(defmethod :board ()
		; (. game :board) -> board
		(def *which* :value (inc (get :which match)))
		(.-> *which* :layout :dirty_all)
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
			(if (= ended +ended_not) "" (cat "  |  " (elem-get (get :ended_texts this) ended)))))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		(when (= id +event_which)
			;another board, and a new game on it
			(def match :opens (dec (get :value *which*)))
			(. match :start (get :opens match) (list))
			(table-board-on)
			(table-new)
			:t)))

(defun main ()
	(table-main (Solitaire)))
