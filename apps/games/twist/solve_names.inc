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

;a wider search, of a puzzle with more to it than three numbers say: all the best positions so many turns on are kept, and
;what each turn makes of each is looked at. The most facts a position is of, how many scores are told apart, and how
;many ways to the end are noted
(defq +sift_facts_most 24 +sift_scores_most 1024 +sift_ends_most 64
	;what the place a position is looked for at is stirred by, among those that are there
	+sift_stir 0x5bd1e995)

;a position: which of its ways each fact is; the one it came from, by its number in the level before; the turn it came by;
;what the turns to it cost; how far off it is, and that and the cost together
(structure +sift_at 0
	(struct ways (* +sift_facts_most +short_size))
	(uint from)
	(ushort turn cost far score)
	(uint spare))
(defq +sift_at_bit 6)

;a fact as it is gone by, each by where it is in the memory: its table, of a ushort for each way and then turn, where how far off each way is, a
;ubyte, and where which column of the table each turn is for it, a ushort
(structure +sift_fact 0
	(long table far columns))

;a search: how many facts and turns; where the cost of each turn is, a ubyte; the level it is at and how many that is, and
;the next, how many of that there are, and may be; the worst score that is kept, and of how many yet; the set of what is in the next
;level, by its number and one more, and the mask of that; how many are at the end, and which
(structure +sift 0
	(long facts turns costs_at from_at from_count to_at to_count to_most worst left set_at set_mask ends)
	(struct end (* +sift_ends_most +long_size))
	(struct scores (* +sift_scores_most +int_size))
	(struct fact (* +sift_facts_most +sift_fact_size))
	(struct next +sift_at_size))

;what it is asked: how many there are of each score, or those that are good enough put in the next level
(enums +sift_do 0
	(enum count keep))
