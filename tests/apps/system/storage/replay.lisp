(report-header "System: Storage, a recording played back: the store at any event, forward and back")

(import "apps/system/storage/replay.inc")

(defq rp (replay-new) rp_lines '(
		"100 m-a peer+ m-b"
		"101 m-a peer+ m-b"
		"110 m-a block+ B1"
		"111 m-a block+ B2"
		"112 m-a object M1 B1 B2"
		"113 m-a set M1 8192 docs/a file"
		"120 m-b meet m-a"
		"121 m-b learnt M1 m-a docs/a file"
		"122 m-b block+ B1"
		"123 m-b fetched B1 m-a"
		"130 m-a block- B2"
		"140 m-a delete - 0 docs/a file"
		"150 m-b gopher G1 docs/a file"
		"151 m-b gopher-step 0 B1 G1 docs/a file"
		"152 m-a gopher-step 1 B2 G1 docs/a file"))
(each (# (replay-add rp %0)) rp_lines)
(assert-list-eq "every line is an event, the members as they came, and a path with a space in it is had whole" '(15 ("m-a" "m-b") "docs/a file")
	(list (length (. rp :find :events)) (. rp :find :members) (elem-get (elem-get (. rp :find :events) 5) +ev_path)))
(defun rp-holds (member) (filter (# (. (replay-held rp member) :find %0)) '("B1" "B2")))
(defun rp-paths () (map (# (replay-path rp %0 "docs/a file")) '("m-a" "m-b")))
(replay-seek rp 6)
(assert-list-eq "five done: m-a keeps both blocks, and has the path, the object is made of its blocks, m-b has not heard of it" '(("B1" "B2") ("M1" :nil) ("B1" "B2"))
	(list (rp-holds "m-a") (rp-paths) (replay-blocks rp "M1")))
(replay-seek rp 12)
(assert-list-eq "eleven: m-a has it deleted, m-b as it learnt it, m-a let go of a block, and who it sees, told twice, is once" '(("-" "M1") ("B1") ("m-b"))
	(list (rp-paths) (rp-holds "m-a") (. (. rp :find :peers) :find "m-a")))
(replay-seek rp 15)
(assert-list-eq "the end: the gopher went to two, its path kept, it is the last that set out, and to its object, and an event of it is known to be" '(2 "docs/a file" "G1" "G1" "G1")
	(list (length (second (replay-walk rp "G1"))) (first (replay-walk rp "G1")) (. rp :find :last_gopher) (. (. rp :find :path_gopher) :find "docs/a file")
		(replay-gopher-tag (elem-get (. rp :find :events) 13))))
(replay-seek rp 4)
(assert-list-eq "back to three: m-a has no path, and has the block it let go of later, m-b keeps nothing, no gopher yet" '((:nil :nil) ("B1" "B2") () :nil)
	(list (rp-paths) (rp-holds "m-a") (rp-holds "m-b") (replay-walk rp "G1")))
(replay-seek rp 0)
(defq rp_seen (. (. rp :find :peers) :find "m-a"))
(replay-seek rp 15)
(assert-list-eq "back to the start, nobody is seen, and forward again to the same end" '(() ("-" "M1")) (list rp_seen (rp-paths)))
(assert-list-eq "an event of the path is about it, one of a block of it, and one of who it sees is not" '(:t :t :nil)
	(map (# (if (replay-about? (elem-get (. rp :find :events) %0) "docs/a file" '("B1" "B2")) :t)) '(5 8 0)))
(replay-trim rp 5)
(assert-list-eq "trimmed, the last five events are kept, it is at the end of them, the store as it was" '(5 5 ("-" "M1"))
	(list (length (. rp :find :events)) (. rp :find :at) (rp-paths)))
(replay-seek rp 0)
(assert-eq "back to the first kept, what was done before stands" "M1" (replay-path rp "m-b" "docs/a file"))

;a recording comes in batches, and mail is not in order: a batch that
;comes before one sent ahead of it has its lines put in their places by
;their times, and one whose place is before what has been done has the
;replay gone back to it first
(defq rp_late (replay-new))
(each! (# (replay-add rp_late %0)) (list rp_lines) 6 -1)
(replay-seek rp_late (length (. rp_late :find :events)))
(each! (# (replay-add rp_late %0)) (list rp_lines) 0 6)
(assert-list-eq "batches the wrong way round, the events are in the order of their times"
	rp_lines (map (const replay-line) (. rp_late :find :events)))
(defq rp_back (. rp_late :find :at))
(replay-seek rp_late 12)
(assert-list-eq "the replay went back to the first that came late, and played on, the store is as if they came in order" '(0 "-" "M1")
	(list rp_back (replay-path rp_late "m-a" "docs/a file") (replay-path rp_late "m-b" "docs/a file")))

;each event is the line it was read from, so a recording saved is one that
;storage -r writes, and opens again the same. A real scene, recorded, is run
;by tests/service/storage
(defq rp_again (replay-new))
(each (# (replay-add rp_again %0)) rp_lines)
(assert-true "every event gives back its line" (every (# (eql (replay-line %1) %0)) rp_lines (. rp_again :find :events)))

;a gopher late at a member goes to its slow lane: the step is tried again,
;it is one step, and the gopher is not one that set out again
(defq rl (replay-new))
(each (# (replay-add rl %0)) '(
		"200 m-a gopher G2 docs/b"
		"201 m-a gopher G3 docs/b"
		"202 m-a gopher-step 0 B1 G2 docs/b"
		"203 m-a gopher-back G2 docs/b"
		"204 m-a gopher-lane G2 docs/b"
		"205 m-a gopher-step 0 B1 G2 docs/b"))
(replay-seek rl 6)
(assert-list-eq "late and tried again in the lane, one step, and the lane is not a setting out" '(1 "G3")
	(list (length (second (replay-walk rl "G2"))) (. (. rl :find :path_gopher) :find "docs/b")))
(defq rd (replay-new))
(each (# (replay-add rd %0)) '(
		"300 m-a gopher G4 docs/c"
		"301 m-a gopher-step 0 B1 G4 docs/c"
		"302 m-a gopher-done G4 docs/c"
		"303 m-b gopher G5 docs/c"))
(replay-seek rd 4)
(defq rd_done (. (. rd :find :path_done) :find "docs/c"))
(replay-seek rd 2)
(assert-list-eq "the last done of an object is kept, one set out after it does not move it, and before it was done, it is not" '("G4" :nil)
	(list rd_done (. (. rd :find :path_done) :find "docs/c")))
(replay-seek rl 4)
(defq rl_steps (length (second (replay-walk rl "G2"))))
(replay-seek rl 3)
(assert-list-eq "back to the back, the step it is to try again is gone, and before it, it is there again" '(0 1) (list rl_steps (length (second (replay-walk rl "G2")))))
