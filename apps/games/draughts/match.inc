;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Draughts, a match: what of one is its own, lib/table/match.inc, its rules, and
; a game as a PDN. As a PDN has it how a game ended is black's first, who
; begins, and a match has white's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/games.inc")
(import "./mind.inc")

;what stands on a square, and how a game ends on the board: the one to move has nothing he can, or it is drawn
(enums +man 0
	(enum none plain king))
(enums +ended +ended_size
	(enum beaten repeated forty))

(defq +ended_texts ''("" "Given up" "Drawn, by agreement" "No move left" "Drawn, the same position a third time"
		"Drawn, forty moves each with nothing taken and only kings moved")
	;so many moves of both, and it is drawn
	+kings_most 80)

(defun result-other (result)
	; (result-other result) -> result
	;with the other side first
	(case result ("1-0" "0-1") ("0-1" "1-0") (:t result)))

(defclass Match () (Table-match "")
	; (Match) -> match
	(. this :start "" (list))

	(defmethod :set_up (from)
		; (. match :set_up from) -> match
		;every game is from the one start
		(def this :mind (list (draughts-opens) (list)))
		this)

	(defmethod :make (move)
		; (. match :make move) -> match
		;nothing there was can come again after a man has moved, or is taken
		(defq mind (get :mind this))
		(enum-bind +mind mind position past)
		(defq king (bits? (elem-get position +position_kings) (code-bit (table-move-from move))))
		(def this :mind (list (draughts-play position move)
			(if (and king (< move (const (<< 1 +move_taken)))) (cat past (list (position-key position))) (list))))
		this)

	(defmethod :moves ()
		; (. match :moves) -> (move ...)
		(draughts-moves (elem-get (get :mind this) +mind_position)))

	(defmethod :text (move)
		; (. match :text move) -> str
		(draughts-text (elem-get (get :mind this) +mind_position) move))

	(defmethod :how ()
		; (. match :how) -> +ended
		(defq mind (get :mind this))
		(enum-bind +mind mind position past)
		(cond
			((empty? (get :legal this)) +ended_beaten)
			((>= (length past) +kings_most) +ended_forty)
			((> (length (filter (# (= %0 key)) (defq key (position-key position) past past))) 1) +ended_repeated)
			(+ended_not)))

	(defmethod :lost? (ended)
		; (. match :lost? +ended) -> :t | :nil
		(or (= ended +ended_resigned) (= ended +ended_beaten)))

	(defmethod :black? ()
		; (. match :black?) -> :t | :nil
		(= (elem-get (elem-get (get :mind this) +mind_position) +position_turn) +turn_black))

	(defmethod :man (at)
		; (. match :man at) -> man
		(defq position (elem-get (get :mind this) +mind_position))
		(enum-bind +position position black white kings)
		(defq bit (code-bit at) kind (if (bits? kings bit) +man_king +man_plain))
		(cond ((bits? black bit) (+ kind +man_black)) ((bits? white bit) kind) (+man_none)))

	(defmethod :leaps (own man at)
		; (. match :leaps own man at) -> :nil | (square ...)
		;the move he comes by is the last there is, or the next, as one is taken back
		(defq now (get :at this) moves (cat (get :moves this) (get :undone this)) out :nil)
		(each (lambda (to from num)
				(when (and (not out) (<= 0 num (dec (length moves))))
					(defq move (elem-get moves num))
					(and (= (to move) at) (>= move (const (<< 1 +move_taken)))
						(setq out (slice (draughts-path (reduce! (const draughts-play) (list moves) (draughts-opens) 0 num) move) 1 -2)))
					(and out (= num now) (setq out (reverse out)))))
			(list table-move-to table-move-from) (list table-move-from table-move-to) (list (dec now) now))
		out)

	(defmethod :men ()
		; (. match :men) -> ((own man at slot) ...)
		;the twelve of each side by the squares they began on, the first eight of them next to the board when taken
		(defq men (slice (get :began this) 0 -1) on (map (# (if (= %0 0) :nil (!))) men) places (slice on 0 -1))
		(each! (lambda (move)
				(defq from (table-move-from move) to (table-move-to move) taken (>> move +move_taken) own (elem-get on from) black (bits? (elem-get men own) +man_black))
				(while (/= taken 0)
					(defq bit (logand taken (neg taken)) at (bit-code bit))
					(setq taken (logxor taken bit))
					(elem-set places (elem-get on at) :nil)
					(elem-set on at :nil))
				(elem-set on from :nil)
				(elem-set on to own)
				(elem-set places own to)
				(if (bits? (code-bit to) (if black +kings_black +kings_white)) (elem-set men own (logior +man_king (logand (elem-get men own) +man_black)))))
			(list (get :moves this)) 0 (get :at this))
		(defq counts (list 0 0))
		(reduce! (lambda (out began man at)
				(when (/= began 0)
					(defq side (if (bits? began +man_black) 1 0) num (elem-get counts side))
					(elem-set counts side (inc num))
					(push out (list (!) man at (if (< num 8) (+ num 8) (- num 8)))))
				out)
			(list (get :began this) men places) (list)))

	(defmethod :write ()
		; (. match :write) -> str
		(defq result (result-other (. this :result)) tags (cat (get :tags this)))
		(pinsert tags "Result" result)
		(games-write tags (push (reduce (lambda (out text)
			(if (= (logand (!) 1) 0) (push out (cat (str (inc (>> (!) 1))) ".")))
			(push out text)) (get :texts this) (list)) result)))

	(defmethod :read (text)
		; (. match :read text) -> :nil | word
		;the first game of a PDN, as far as it can be read, and the word that is no move, if any
		(bind '(tags words) (games-words text))
		(defq position (draughts-opens) moves (list) result "*" wrong :nil)
		(some (lambda (word)
				;a number may stand against its move, 1.11-15
				(defq dot (rfind "." word) word (if dot (slice word dot -1) word))
				(cond
					((or (empty? word) (every (# (find %0 "0123456789")) word)) :nil)
					((find word +games_results) (setq result (result-other word)) :t)
					((defq move (draughts-read position (draughts-moves position) word))
						(push moves move) (setq position (draughts-play position move)) :nil)
					(:t (setq wrong word))))
			words)
		(def this :tags tags)
		(. this :start "" moves)
		;what ended by a word is known by its result alone
		(if (= (. this :ended) +ended_not)
			(case result
				("1/2-1/2" (. this :say +ended_agreed))
				(("1-0" "0-1") (. this :say +ended_resigned result))))
		wrong))
