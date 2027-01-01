;rooms.txt is a file as game.lisp is, made here, of a sector of our own: a
;walkway up stairs, a pool, a crate, a low place, and a gate to a room
;behind. And what is about it that is not a sector, a letter that is a
;quote among it, and one cut short
(defq +tl_text (load (cat (path-to-file) "rooms.txt"))
	tl_sectors (source-sectors +tl_text) tl_plan (plan-make (first tl_sectors)))
