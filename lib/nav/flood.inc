;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a flood: everything that can be come to from a start, the nearest first,
; and the way to each. What is come to is a state, a number: a node, such
; as a cell of a maze, and the rest of it, what is left to use, which
; doors are open, the node the most of it, node * unit + rest.
;
; What a step does is kept as what it adds to the number of a state, in a
; table, +flood_ways of them for each node, and then one more for each, its
; last step. Most steps of a game add the same whatever the rest of a state
; is, and 0 is no step at all. Where it is not the same, the table has
; +flood_ask or +flood_each, and the flood stops there and gives back
; which: whoever knows the rules of the game works out what the steps from
; that one state are, and goes on with them given. So the rules are in
; Lisp, once, and the going round is not.
;
;	(defq flood (Flood adds nodes))
;	(flood-from flood start)
;	(while (< (flood-go flood) (flood-count flood)) ...)
;
; It is in VP, ./lisp.vp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")
(import "./consts.inc")

(ffi "lib/nav/flood_on" flood-on)
; (flood-on adds visits came edges lefts params row i many) -> i
(ffi "lib/nav/flood_back" flood-back)
; (flood-back visits edges seen queue) -> num

;module
(env-push)

(defun flood (adds nodes &optional unit most opens held spends edged)
	; (flood adds nodes [unit most opens held spends edged]) -> flood
	;a flood by a table of steps, of so many nodes, unit states to each, 1
	;if not given. A rest of the last step's uses left, 0 to most less one,
	;is times opens in it: that step takes one, in what it adds, and is not
	;gone by with none, and a state come to with no more of them than it was
	;before is not gone on from. With spends, two numbers, a use of each,
	;0 to held less one of them, may be wasted; and edged if every step is
	;to be kept, for (flood-back), and then all states are gone on from
	(setd unit 1 most 1 opens 1 held 1 spends '(1 1))
	(defq many (* nodes unit))
	(list adds (nums) (fill (cap many (nums)) many -1) (nums)
		(if (or edged (= most 1)) (nums) (fill (cap (/ many most) (nums)) (/ many most) -1))
		(nums nodes unit most opens held (first spends) (second spends) (if edged 1 0)) 0))

(defun flood-count (this)
	; (flood-count flood) -> num
	;how many states have been come to
	(/ (length (elem-get this +flood_visits)) +flood_visit_size))

(defun flood-from (this state)
	; (flood-from flood state) -> flood
	;a state to go from, if it has not been come to
	(when (= (elem-get (elem-get this +flood_came) state) -1)
		(elem-set (elem-get this +flood_came) state (flood-count this))
		(push (elem-get this +flood_visits) state -1 -1 -1))
	this)

(defun flood-visit (this i field)
	; (flood-visit flood i field) -> num
	;of the state come to so many after the first, a +flood_visit field
	(elem-get (elem-get this +flood_visits) (+ (* i +flood_visit_size) field)))

(defun flood-go (this &optional row many)
	; (flood-go flood [row many]) -> num
	;on from where it was, no more than so many states, 4096 if not given,
	;and how many have been gone on from: all of them, or the next of them
	;is one whose steps are to be asked. With a row, +flood_row numbers,
	;those are what the steps add to the first
	(setd row (nums) many 4096)
	(bind '(adds visits came edges lefts params at) this)
	(elem-set this +flood_at (setq at (flood-on adds visits came edges lefts params row at many)))
	at)

(defun flood-way (this i)
	; (flood-way flood i) -> (step ...)
	;the steps that came to a state from the one it was all begun from
	(defq out (list))
	(while (/= (defq from (flood-visit this i +flood_visit_from)) -1)
		(push out (flood-visit this i +flood_visit_step))
		(setq i from))
	(reverse out))

(defun flood-lost (this ends)
	; (flood-lost flood ends) -> num
	;of a flood that was edged, how many of the states come to have no way
	;to any of some, each by how many were come to before it
	(defq many (flood-count this))
	(- many (flood-back (elem-get this +flood_visits) (elem-get this +flood_edges) (fill (cap many (nums)) many 0) (reduce (const push) ends (nums)))))

;module
(export-symbols '(flood flood-lost flood-from flood-count flood-visit flood-go flood-way))
(env-pop)
