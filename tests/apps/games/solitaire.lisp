(import "apps/games/solitaire/match.inc")
(import "apps/games/solitaire/board.inc")
(import "apps/games/solitaire/solve.inc")

(report-header "Solitaire: its boards, a game kept as text, the way to the groove, and its solver")

(defun so-after (position which)
	; (so-after bits which) -> (bits ...)
	;every position a jump on from one
	(reduce (lambda (out (from over to))
			(if (and (bits? position (<< 1 from)) (bits? position (<< 1 over)) (not (bits? position (<< 1 to))))
				(push out (logxor position (<< 1 from) (<< 1 over) (<< 1 to)))
				out))
		(peg-jumps which) (list)))

(defun so-levels (which most)
	; (so-levels which num) -> (num ...)
	;how many positions there are so many jumps on
	(defq level (list (peg-start which)))
	(map! (lambda ()
		(defq seen (Fset 101))
		(each (lambda (position) (each (# (. seen :insert %0)) (so-after position which))) level)
		(setq level (list))
		(. seen :each (# (push level %0)))
		(length level)) '() 0 most))

;for the English board these are known: one jump wrong and none of them is right
(assert-list-eq "positions so many jumps on" '(4 12 60 296 1338) (so-levels +peg_first 5))
(assert-list-eq "holes and jumps" '((15 36) (33 76) (37 92) (45 108))
	(map! (# (list (length (peg-holes (!))) (length (peg-jumps (!))))) '() 0 (length *peg_boards*)))

;a game is its board and its jumps, and comes back from text as it was; what is no jump of it is said
(defq so_match (Match) so_again (Match) so_text "Triangle a3-a1 c3-a3 a4-a2")
(assert-list-eq "read, and written the same" (list :nil so_text) (list (. so_match :read so_text) (. so_match :write)))
(assert-list-eq "what is no jump, and no board" '("d4-d5" "Square")
	(list (. so_again :read "English d2-d4 d4-d5") (. so_again :read "Square a1-a3")))
;every marble is somewhere, those taken each at a slot of its own
(assert-list-eq "marbles, and the slots of those taken" '(14 (0 1 2))
	(progn (defq so_men (. so_match :men))
		(list (length so_men) (sort (map (const last) (filter (# (not (third %0))) so_men)) (const -)))))

;one that is taken sets off from its hole and ends at its place in the groove, and goes back the way it came. Once
;down in it, it stays in it
(defq so_board (Peg-board +peg_first) so_hole (. so_board :place (defq so_at (+ 2 (* 5 +hole_rank)))) so_slot (. so_board :aside :nil 0))
(defun so-off (a b) (n2i (* 1000d (vec-length (nums-sub a b)))))
(assert-list-eq "there and back" '(0 0 0 0)
	(list (so-off so_hole (. so_board :over so_hole so_slot 0d 85d)) (so-off so_slot (. so_board :over so_hole so_slot 1d 85d))
		(so-off so_slot (. so_board :over so_slot so_hole 0d 85d)) (so-off so_hole (. so_board :over so_slot so_hole 1d 85d))))
(assert-list-eq "round the groove" '(0 0)
	(map (# (n2i (* 1000d (- (far-out (. so_board :over so_hole so_slot %0 85d)) +groove_out)))) '(0.5d 0.9d)))
;a click is of the hole it is nearest, and of none out by the groove
(assert-list-eq "the hole a place is at" (list so_at :nil)
	(list (. so_board :at (nums-add so_hole (doubles 9d 0d -9d))) (. so_board :at so_slot)))

;a way from the start of each board, its jumps those the game lets be made, to one marble, and that in the hole that
;was empty where there is a way to that
(assert-list-eq "solved from the start" (list +ended_home +ended_home +ended_one +ended_home)
	(map! (lambda ()
		(. so_match :start (!) (list))
		(each (lambda (move) (if (find move (get :legal so_match)) (. so_match :play move)))
			(second (peg-solve (!) (get :mind so_match))))
		(. so_match :ended)) '() 0 (length *peg_boards*)))

;of the triangle some positions eight jumps on, a third of them such as can be solved, by looking at all that comes
;of each: the solver is right of every one
(defun so-solved? (position)
	; (so-solved? bits) -> :t | :nil
	(defq level (list position))
	(while (and (nempty? level) (> (bitcnt (first level)) 1))
		(defq seen (Fset 101))
		(each (lambda (position) (each (# (. seen :insert %0)) (so-after position 0))) level)
		(setq level (list))
		(. seen :each (# (push level %0))))
	(nempty? level))

(defq so_level (list (peg-start 0)))
(times 8 (setq so_level (reduce! (lambda (out position)
		(each (# (unless (find %0 out) (push out %0))) (so-after position 0)) out) (list so_level) (list) 0 (min 12 (length so_level)))))
(assert-list-eq "what can be solved, and what can not" (map (# (if (so-solved? %0) +solved_way +solved_no_way)) so_level)
	(map (# (first (peg-solve 0 %0))) so_level))

;a game that was kept is of its own board, and so is a new one after it: what is on the table is that board
(defq kept_match (Match))
(. kept_match :read "Triangle c3-a1")
(. kept_match :start (get :opens kept_match) (list))
(assert-eq "a new game is on the board of the one before" "Triangle" (. kept_match :write))
