;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a game at a table has of its own, asked for by ./play.inc: a class of this
; one has those it wants in place of these, and sets, before all else, what it is
; called and its men.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./games.inc")
(import "./board.inc")
(import "./sets.inc")
(import "./vars.inc")

(defclass Table-game (name version) :nil
	; (Table-game name version) -> game
	;its name, and the version of what is kept of it; how many mailboxes it has of its own, from +select_size;
	;how high a man of each kind is, and half how wide, for one to be picked by where he is seen; the words
	;for how a game ends, by +ended; is a1 a light square; and its famous games, a file, the folder of downloads/ its others go in, and
	;how the name of such a file ends
	(def this :name name :version version :mboxes 0 :man_highs '() :man_half 0d :ended_texts '()
		:famous "" :folder "" :ending "" :light_a1 :nil
		;who plays to begin with, or :nil for a game of one; and the views it has, by the signs of its window
		:sides (list +by_person +by_machine) :seats (list +seat_white +seat_black +seat_over)
		;the sizes of its picture, how many sets it has, how much more light comes from the room, and
		;from straight over are its lines side by side, 1, as a board is best seen, or as an eye sees it, 0
		:solve_bar :nil :over_flat 1d :room_more (doubles 0d 0d 0d) :sizes +sizes :sets (length *table_sets*))

	(defmethod :board ()
		; (. game :board) -> board
		;what it is played on, its men to come, a (Table-desk)
		(Table (. this :men) (get :light_a1 this)))

	(defmethod :men ()
		; (. game :men) -> (men men)
		;white's men and black's, (Table)
		'())

	(defmethod :stuffs (num)
		; (. game :stuffs num) -> :nil | (name ...)
		;what white's body, trim and jewel are of in a set, and black's, if not as the set has them
		:nil)

	(defmethod :materials (num lamp_on)
		; (. game :materials num :t|:nil) -> (name ...)
		;what each +part is of in a set, the lamp lit or not
		(table-materials num lamp_on (. this :stuffs num)))

	(defmethod :sun_way (way)
		; (. game :sun_way way) -> way
		;where the sun's light comes from, and the moon's, where the day has it if the game does not say
		way)

	(defmethod :lamp ()
		; (. game :lamp) -> (at way big)
		;the lamp that comes on as it gets dark: where it shines from, which way, and how big it is, for how soft its
		;shadows are
		(list (const (doubles (n2d +table_lamp_x) (n2d (- +table_lamp_high 3)) 0d)) (const (doubles 0d -1d 0d)) +lamp_big))

	(defmethod :go ()
		; (. game :go) -> :t | :nil
		;the match is at another place: does the game see to it how that is come to, and not as men go, (table-go)
		:nil)

	(defmethod :put ()
		; (. game :put) -> :t | :nil
		;all that moves put where it is now, if it is the game that moves it, (table-put), glide :nil once it is there
		:nil)

	(defmethod :lay ()
		; (. game :lay) -> :t | :nil
		;all that moves laid on the board and sent, if it is no men, (table-lay)
		:nil)

	(defmethod :pointer (msg buttons at)
		; (. game :pointer msg buttons (x y)) -> :t | :nil
		;the pointer on the picture, if it does what the game says and not what it does to men and a board
		:nil)

	(defmethod :thinker (task_mbox reply_mbox)
		; (. game :thinker task_mbox reply_mbox) -> think
		;who thinks of the machine's moves: has :deep and :best, and (:begin mind) (:stop) (:known?) (:refresh)
		;(:launched msg) (:heard msg), mind what the match has as its :mind. :nil for a game with no machine to play
		:nil)

	(defmethod :open ()
		; (. game :open)
		;the window is there, and what there is to play at, but nothing of how it was left
		:nil)

	(defmethod :keep ()
		; (. game :keep) -> :nil | tree
		;what it has of its own to be found again as it is next opened
		:nil)

	(defmethod :keep_back (kept)
		; (. game :keep_back tree)
		;what it kept so, had back
		:nil)

	(defmethod :auto_time ()
		; (. game :auto_time) -> us
		;how long there is from one move to the next of a game that plays itself
		+auto_time)

	(defmethod :solving (on)
		; (. game :solving :t|:nil)
		;the button of one that solves itself, in its :solve_bar, lit while it looks for a way and plays it
		(if (get :solve_bar this) (def (. (first (. (get :solve_bar this) :children)) :dirty) :highlighted on)))

	(defmethod :close ()
		; (. game :close)
		;the window goes: what it holds of its own is let go of
		:nil)

	(defmethod :result_as (result)
		; (. game :result_as result) -> result
		;what a file says of how a game ended, white's first
		result)

	(defmethod :timed (text)
		; (. game :timed text) -> :nil | ((us us) ...)
		;what each side had used of its time at each place of the match, just read of that text, if it tells
		:nil)

	(defmethod :making ()
		; (. game :making) -> (what left)
		;what the first frame waits for, and how much of it is left, (hold-on?)
		'("" 0))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		;is it an event of its own, which is then seen to
		:nil)

	(defmethod :mail (idx msg)
		; (. game :mail idx msg)
		;what came to a mailbox of its own
		:nil)

	(defmethod :key (key)
		; (. game :key scode) -> :t | :nil
		;is a key that is pressed its own, which is then seen to
		:nil)

	(defmethod :man_box (at man)
		; (. game :man_box at man) -> (lo hi)
		;the box about a man on a square, or all there are of them, that he is picked by where he is seen
		(defq place (. board :place at) half (get :man_half this))
		(list (nums-sub place (doubles half 0d half))
			(nums-add place (doubles half (n2d (elem-get (get :man_highs this) (dec (logand man +man_kind)))) half))))

	(defmethod :pressed (at)
		; (. game :pressed at) -> :t | :nil
		;a square is clicked by a person whose move it is: is that something of the game's own, which is then done
		:nil)

	(defmethod :undo ()
		; (. game :undo) -> :t | :nil
		;what was done last taken back, if the game says how much that is: else it is a move, and the machine's
		;answer to it, one after the other
		:nil)

	(defmethod :redo ()
		; (. game :redo) -> :t | :nil
		;the same of what is made again
		:nil)

	(defmethod :lately (texts at)
		; (. game :lately (str ...) at) -> str
		;the last moves before a place in the match, as the line of status has them
		(join (map! (# (cat (if (= (logand (!) 1) 0) (cat (str (inc (/ (!) 2))) ". ") "") %0)) (list texts) (logand (max 0 (- at 6)) -2) at) " "))

	(defmethod :choose (moves)
		; (. game :choose (move ...)) -> :nil | move
		;of more than one way from a square to another, the one to go, or :nil and it asks, those kept in made
		(first moves))

	(defmethod :known ()
		; (. game :known) -> :nil | move
		;a move the machine makes with no thought
		:nil)

	(defmethod :names ()
		; (. game :names) -> str
		;who plays a game that is shown, before all else that is said
		(defq tags (get :tags match))
		(if (pfind tags "White") (cat (apply (const games-said) (map (# (ifn (pfind tags %0) "?")) '("White" "Black" "Date" "Event"))) "  |  ") ""))

	(defmethod :asks ()
		; (. game :asks) -> :nil | str
		;what it asks of the one playing
		:nil)

	(defmethod :stands (ended black)
		; (. game :stands +ended :t|:nil) -> str
		;how it stands, or how it ended, black to move or white
		(cond
			((and (= ended +ended_resigned) (defq won (get :won match))) (if (eql won "1-0") "White wins" "Black wins"))
			((. match :lost? ended) (cat (elem-get (get :ended_texts this) ended) ", " (if black "white" "black") " wins"))
			((/= ended +ended_not) (elem-get (get :ended_texts this) ended))
			((cat (if black "Black" "White") " to move" (. this :warns)))))

	(defmethod :warns ()
		; (. game :warns) -> str
		;what the one to move is to know, after that it is theirs
		"")

	(defmethod :called ()
		; (. game :called) -> str
		;what the way it has gone is called
		""))
