(import "apps/games/solitaire/match.inc")
(import "apps/games/solitaire/board.inc")

(report-header "Solitaire: its boards, a game kept as text, and the way to the groove")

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
(assert-list-eq "holes and jumps" '((15 36) (33 76) (37 92))
	(map! (# (list (length (peg-holes (!))) (length (peg-jumps (!))))) '() 0 (length *peg_boards*)))

;a game is its board and its jumps, and comes back from text as it was; what is no jump of it is said
(defq so_match (Match) so_again (Match) so_text "Triangle a3-a1 c3-a3 a4-a2")
(assert-eq "read" :nil (. so_match :read so_text))
(assert-eq "written" so_text (. so_match :write))
(assert-list-eq "what is no jump, and no board" '("d4-d5" "Square")
	(list (. so_again :read "English d2-d4 d4-d5") (. so_again :read "Square a1-a3")))
;every marble is somewhere, those taken each at a slot of its own
(assert-list-eq "marbles, and the slots of those taken" '(14 (0 1 2))
	(progn (defq so_men (. so_match :men))
		(list (length so_men) (sort (map (const last) (filter (# (not (third %0))) so_men)) (const -)))))

;one that is taken sets off from its hole and ends at its place in the groove, and goes back the way it came. Once
;down in it, it stays in it
(defq so_board (Peg-board +peg_first) so_hole (. so_board :place 0x52) so_slot (. so_board :aside :nil 0))
(defun so-off (a b) (n2i (* 1000d (vec-length (nums-sub a b)))))
(assert-list-eq "there and back" '(0 0 0 0)
	(list (so-off so_hole (. so_board :over so_hole so_slot 0d 85d)) (so-off so_slot (. so_board :over so_hole so_slot 1d 85d))
		(so-off so_slot (. so_board :over so_slot so_hole 0d 85d)) (so-off so_hole (. so_board :over so_slot so_hole 1d 85d))))
(assert-list-eq "round the groove" '(0 0 0)
	(map (# (n2i (* 1000d (- (far-out (. so_board :over so_hole so_slot %0 85d)) +groove_out)))) '(0.5d 0.7d 0.9d)))
;a click is of the hole it is nearest, and of none out by the groove
(assert-list-eq "the hole a place is at" '(0x52 :nil)
	(list (. so_board :at (nums-add so_hole (doubles 9d 0d -9d))) (. so_board :at so_slot)))
