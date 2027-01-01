(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/table/play.inc")
(import "./pieces.inc")
(import "./match.inc")
(import "./think.inc")

(enums +event +event_size
	(enum archive))

(table-window "Draughts"
	((ui-buttons ("Archive") +event_archive)))

(defclass Draughts () (Table-game "Draughts" 100)
	; (Draughts) -> game
	;its men are on the light squares, as clear ones on dark squares are not told from black
	(def this :famous (cat *app_root* "data/famous.pdn") :folder "draughts" :ending ".pdn"
		:man_highs '(7 16) :man_half (const (n2d 15)) :ended_texts +ended_texts :light_a1 :t)

	(defmethod :men ()
		; (. game :men) -> (men men)
		(piece-sides (draughts-men)))

	(defmethod :stuffs (num)
		; (. game :stuffs num) -> (name ...)
		;in the first set both sides are of crystal, and told by what is let in: clear men and dark were not told
		;apart. In the others that is of what they are
		(bind '(& white white_trim & black black_trim &ignore) (elem-get *table_sets* num))
		(if (= num 0) '(:crystal :gold :pearl :crystal :gold :onyx) (list white white_trim white black black_trim black)))

	(defmethod :thinker (task_mbox reply_mbox)
		; (. game :thinker task_mbox reply_mbox) -> think
		(Think task_mbox reply_mbox))

	(defmethod :open ()
		; (. game :open)
		(setq match (Match)))

	(defmethod :result_as (result)
		; (. game :result_as result) -> result
		(result-other result))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		(when (= id +event_archive)
			(defq player (trim (get :clear_text *player*)))
			(table-games-ask (if (eql player "") "looking in the archive..." (cat "looking for " player " in the archive..."))
				(cat *app_root* "games.inc") `(archive-games ,player))
			:t))

	(defmethod :known ()
		; (. game :known) -> :nil | move
		;a game begins as it may, and a move there is no other for needs no thought
		(defq moves (get :legal match))
		(if (or (= (get :at match) 0) (= (length moves) 1)) (elem-get moves (random (length moves)))))

	(defmethod :warns ()
		; (. game :warns) -> str
		(defq moves (get :legal match))
		(if (and (nempty? moves) (>= (first moves) (const (<< 1 +move_taken)))) ", and must take" "")))

(defun main ()
	(table-main (Draughts)))
