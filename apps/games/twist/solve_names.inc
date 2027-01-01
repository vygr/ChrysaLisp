;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, names only: what the native of its solver, ./lisp.vp, and its Lisp,
; ./solve.inc, both say of a search.
;
; What matters of a puzzle is a few numbers, two of its own and one that both are
; looked at with, and a table of each says what it is after any turn. Another
; table, of a byte for each two that go together, has how many turns it is off
; being done, at the least: so far, and there is no use in going on that way.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")

;the most turns there are to choose from, and with none the most that may be the last, and the most that are made one after another
(defq +find_turns_most 32 +find_afters 33 +find_deep 32
	;a place of a table of how far off that is not known yet
	+find_unknown 255)

;a place on the way: its three numbers, and which turn is next tried from it
(structure +find_level 0
	(long first second shared turn))

;a search: how many turns there are, how many the shared number may be; where in the memory each table is, by its
;bytes; how long the way is to be, where it is at, and how many it may look at before it gives way
(structure +find 0
	(long turns shareds)
	(long first_at second_at shared_at first_off second_off)
	(long long_as level looks)
	;of filling a table of how far off: where it is, that of its own number, how many of that there are, and how far
	;off those are that it goes on from
	(long fill_at fill_of fill_count fill_far)
	;which turns may come after each, a bit for each of them, and after none
	(struct after (* +find_afters +long_size))
	(struct levels (* +find_deep +find_level_size)))

;what it is asked, and what a search says
(enums +find_do 0
	(enum fill search))
(enums +found 0
	(enum more way none))
