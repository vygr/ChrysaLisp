;assures apps/games/draughts/rules apps/games/draughts/mind apps/games/draughts/match
;assures apps/games/draughts/think apps/games/draughts/thinker apps/games/draughts/pieces
;stands on the files of apps/games/draughts/data/ .pdn
(import "apps/games/draughts/think.inc")
(import "apps/games/draughts/pieces.inc")
(import "apps/games/draughts/match.inc")

(report-header "Draughts: its rules, its notation, and that it plays")

;how many positions there are so many moves on is known: one rule wrong and none of these is right
(defq dg_level (list (draughts-opens)))
(assert-list-eq "positions so many moves on" '(7 49 302 1469 7361)
	(map (lambda (&ignore)
		(setq dg_level (reduce (lambda (out position)
			(reduce (# (push %0 (draughts-play position %1))) (draughts-moves position) out)) dg_level (list)))
		(length dg_level)) '(0 1 2 3 4)))

(defun dg-at (turn men kings other other_kings)
	; (dg-at +turn (num ...) (num ...) (num ...) (num ...)) -> position
	;by the squares as draughts numbers them, those of the one to move first
	(defq mask (# (reduce (lambda (out num) (logior out (elem-get *bits* (dec num)))) %0 0))
		ours (logior (mask men) (mask kings)) theirs (logior (mask other) (mask other_kings)) kings (logior (mask kings) (mask other_kings)))
	(if (= turn +turn_black) (list ours theirs kings turn) (list theirs ours kings turn)))

(defun dg-moves (&rest position)
	; (dg-moves +turn (num ...) ...) -> (str ...)
	(defq position (apply (const dg-at) position))
	(sort (map (# (draughts-text position %0)) (draughts-moves position)) (const cmp)))

(assert-list-eq "who can take must, on to the last of them, and a man at the far edge goes no further"
	'(("10x17x26") ("22x31") ("18x9x2") ("15x24x31x22x15"))
	(list (dg-moves +turn_black '(10 1) '() '(14 22 27) '()) (dg-moves +turn_black '(22) '() '(26 27) '())
		(dg-moves +turn_white '() '(18) '(14 5 6 1) '()) (dg-moves +turn_black '() '(15) '(18 26 27 19) '())))

;every game that comes with it is played to its end, written and read again the same, and ends as it says
(defq dg_file "apps/games/draughts/data/famous.pdn" dg_games (games-list dg_file) dg_match (Match))
(assert-list-eq "famous games that can not be played, or not written and read the same" '()
	(filter (lambda (game)
		(task-slice)
		(defq wrong (. dg_match :read (games-one dg_file game)) moves (get :moves dg_match) ends (. dg_match :result) text (. dg_match :write))
		(or wrong (empty? moves) (nql ends (result-other (elem-get game +games_result)))
			(progn (. dg_match :read text) (or (nql (str moves) (str (get :moves dg_match))) (nql ends (. dg_match :result))))))
		dg_games))

;a game of 1841 that ends with three taken by one who is then a king
(. dg_match :read (games-one dg_file (first dg_games)))
(defq dg_men (. dg_match :men) dg_last (first (filter (# (eql (third %0) (first *codes*))) dg_men)))
(assert-list-eq "who was taken is off the board, each with a place of his own, and the rest are where the board has them" '(:t :t :t)
	(list (every (lambda ((own man at &ignore)) (or (not at) (= man (. dg_match :man at)))) dg_men)
		(= (length (filter (const third) dg_men)) (length (filter (# (/= (. dg_match :man %0) +man_none)) *codes*)))
		(every (# (= 1 %0)) (map (lambda (slot) (length (filter (lambda ((own man at place)) (and (= place slot) (bits? man +man_black))) dg_men))) '(0 1 2 3 8 9 10 11 12 13 14 15)))))
(assert-list-eq "he leaps to each square he takes from, and back by them as it is taken back" '((26 17 10 1) (1 10 17 26))
	(map (lambda ((at from to)) (. dg_match :show at)
		(map (const square-num) (cat (list from) (. dg_match :leaps (first dg_last) (second dg_last) to) (list to))))
		(list (list 44 (elem-get *codes* 25) (first *codes*)) (list 43 (first *codes*) (elem-get *codes* 25)))))

;two kings that go to and fro: the third time it is the same it is drawn
(defun dg-ended (position &rest texts)
	; (dg-ended position str ...) -> +ended
	(def dg_match :at 0 :moves (list) :texts (list) :said :nil :mind (list position (list)) :legal (draughts-moves position))
	(each (# (. dg_match :play (draughts-read (first (get :mind dg_match)) (get :legal dg_match) %0))) texts)
	(. dg_match :ended))
(defq dg_kings (dg-at +turn_black '() '(1) '() '(32)))
(assert-list-eq "drawn as it comes the third time, and lost by one who can not move" (list +ended_not +ended_repeated +ended_beaten)
	(list (dg-ended dg_kings "1-6" "32-27" "6-1" "27-32") (dg-ended dg_kings "1-6" "32-27" "6-1" "27-32" "1-6" "32-27" "6-1" "27-32")
		(dg-ended (dg-at +turn_black '(4) '() '(8 11) '()))))

;who thinks: gives one to take two, and a position goes to another task and back
(defq dg_select (list (mail-mbox) (mail-mbox) (mail-mbox)) dg_think (Think (first dg_select) (second dg_select) 3)
	dg_mind (list (dg-at +turn_white '(32 27 31) '() '(19 20 12) '()) (list 5 7)))
(assert-eq "a mind said and read again" (str dg_mind) (str (mind-of (mind-state dg_mind))))
(. dg_think :begin dg_mind)
(while (< (get :deep dg_think) 7)
	(mail-timeout (third dg_select) +second 0)
	(defq msg (mail-read (elem-get dg_select (defq idx (mail-select dg_select)))))
	(case idx
		(0 (. dg_think :launched msg))
		(1 (. dg_think :heard msg))
		(:t (. dg_think :refresh))))
(. dg_think :stop)
(defq dg_plain (mind-search dg_mind 7 (mind-table 12) 0xfff (# :t)))
;what it is worth may be from deeper than was asked, had of another by the table, so that is as the timing has it
(assert-eq "the thinkers find what one alone finds" (draughts-text (first dg_mind) (last dg_plain)) (draughts-text (first dg_mind) (get :best dg_think)))

;what it is worth is the other way about for the other side
(assert-eq "the two sides are judged alike" (position-worth (dg-at +turn_black '(1 9 15) '(22) '(32 31) '()))
	(position-worth (dg-at +turn_white '(32 24 18) '(11) '(1 2) '())))
