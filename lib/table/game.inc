;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a game at a table has of its own, asked for by ./play.inc: a class of this
; one has those it wants in place of these, and sets, before all else, what it is
; called and its men.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./games.inc")

(defclass Table-game (name version) :nil
	; (Table-game name version) -> game
	;its name, and the version of what is kept of it; how many mailboxes it has of its own, from +select_size;
	;how high a man of each kind is, and half how wide, for one to be picked by where he is seen; the words
	;for how a game ends, by +ended; is a1 a light square; and its famous games, a file, the folder of downloads/ its others go in, and
	;how the name of such a file ends
	(def this :name name :version version :mboxes 0 :man_highs '() :man_half +double_0 :ended_texts '()
		:famous "" :folder "" :ending "" :light_a1 :nil)

	(defmethod :men ()
		; (. game :men) -> (men men)
		;white's men and black's, (Table)
		'())

	(defmethod :stuffs (num)
		; (. game :stuffs num) -> :nil | (name ...)
		;what white's body, trim and jewel are of in a set, and black's, if not as the set has them
		:nil)

	(defmethod :thinker (task_mbox reply_mbox)
		; (. game :thinker task_mbox reply_mbox) -> think
		;who thinks of the machine's moves: has :deep and :best, and (:begin mind) (:stop) (:known?) (:refresh)
		;(:launched msg) (:heard msg), mind what the match has as its :mind
		:nil)

	(defmethod :open ()
		; (. game :open)
		;the window is there, and what there is to play at, but nothing of how it was left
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

	(defmethod :warns ()
		; (. game :warns) -> str
		;what the one to move is to know, after that it is theirs
		"")

	(defmethod :called ()
		; (. game :called) -> str
		;what the way it has gone is called
		""))
