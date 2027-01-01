;assures apps/games/backgammon/rules apps/games/backgammon/match apps/games/backgammon/mind apps/games/backgammon/think
;assures apps/games/backgammon/thinker apps/games/backgammon/train apps/games/backgammon/train_child
;stands on the files of apps/games/backgammon/data/ .tre
(import "apps/games/backgammon/think.inc")
(import "apps/games/backgammon/train.inc")
(import "apps/games/backgammon/match.inc")

(report-header "Backgammon: its rules, its match, and that it plays")

(defun bg-men (&rest places)
	; (bg-men (point many) ...) -> men
	;so many on each, and the rest off
	(defq men (reduce (lambda (men (at many)) (elem-set men at many)) places (nums 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)))
	(elem-set men +men_off (- +men_many (reduce (const +) men 0))))

(defun bg-steps (ours theirs &rest dice)
	; (bg-steps ours theirs die ...) -> ((point die) ...)
	(sort (men-steps ours theirs dice) (# (if (= (first %0) (first %1)) (- (second %0) (second %1)) (- (first %0) (first %1))))))

;a man at 24 and all of the other side's points that his dice would come to but those said
(assert-list-eq "a man on the bar first; both dice if it can be; the higher if only one; off only when all are home, and from behind first"
	'(((25 3)) ((10 2)) ((10 6)) () ((6 6) (6 5)) ((3 5)) ((8 2) (8 3)))
	(list
		;one on the bar with the six shut
		(bg-steps (bg-men '(25 1) '(13 2)) (bg-men '(6 2)) 6 3)
		;the five first leaves nothing for the two, the two first lets the five go
		(bg-steps (bg-men '(10 1)) (bg-men '(20 2) '(22 2)) 5 2)
		;either can go but not both: six it is
		(bg-steps (bg-men '(10 1)) (bg-men '(23 2)) 6 2)
		;none at all
		(bg-steps (bg-men '(25 2)) (bg-men '(6 2) '(4 2)) 6 4)
		(sort (bg-steps (bg-men '(6 2) '(3 1)) (bg-men) 6 5) (# (- (second %1) (second %0))))
		;from further on than he has to go, as there is none behind him
		(bg-steps (bg-men '(3 1)) (bg-men) 5)
		;one still to come home
		(bg-steps (bg-men '(8 1) '(2 3)) (bg-men '(24 2)) 3 2)))

;counted by brute force, apart from this
(assert-list-eq "how many ways there are to play a throw as a game begins" '(16 8 10 17 42 73 11 4)
	(map (# (length (men-plays (men-opens) (men-opens) %0))) '((3 1) (5 1) (6 1) (4 3) (1 1 1 1) (3 3 3 3) (6 6 6 6) (5 5 5 5))))

;a throw is of the game's seed and how many there were, so it is no other when it is taken back
(defq bg_first (map! (# (dice-thrown (!) 0)) '() 0 300) bg_throws (map! (# (dice-thrown 7 (inc (!)))) '() 0 3600))
(assert-true "the first dice are never alike, and either side may have the higher"
	(and (notany (# (= (first %0) (second %0))) bg_first) (< 110 (length (filter (# (> (first %0) (second %0))) bg_first)) 190)))
(assert-list-eq "each double comes some hundred times in 3600, and each other throw two hundred" '()
	(filter (lambda ((throw many want)) (> (abs (- many want)) (/ want 2)))
		(map (lambda ((throw chance)) (list throw (length (filter (# (and (= (first %0) (first throw)) (= (second %0) (second throw)))) bg_throws)) (if (= (first throw) (second throw)) 100 200))) *throws*)))

;games the network plays with itself
(defq bg_net (mind-net) bg_match (Match))
(defun bg-game (seed)
	; (bg-game seed) -> match
	(. bg_match :start seed (list))
	(while (nempty? (defq legal (get :legal bg_match)))
		(defq move (first legal))
		(unless (= (table-move-from move) +at_dice)
			(bind '(black & & dice &ignore) (get :mind bg_match))
			(bind '(ours theirs) (. bg_match :sides))
			(bind '(play &ignore) (men-best bg_net (men-plays ours theirs dice)))
			(setq move (gone-by black (elem-get play +play_at) (elem-get play +play_die))))
		;what is best is always one that may be done
		(. bg_match :play (if (find move legal) move (throw "No such move !" move))))
	bg_match)
(assert-list-eq "a game ends with all of one side's off, every man has a place of his own, and it is the same written and read, taken back and made again" '()
	(filter (lambda (seed)
			(task-slice)
			(bg-game seed)
			(defq text (. bg_match :write) places (sort (map (const third) (. bg_match :men)) (const -))
				ended (find +men_many (map (# (abs (. bg_match :many %0))) (list +at_off_white +at_off_black))))
			(. bg_match :undo 9)
			(times 9 (. bg_match :redo))
			(defq again (. bg_match :write))
			(. bg_match :read text)
			(nand ended (= (length (unique places)) (* 2 +men_many)) (eql again text) (eql (. bg_match :write) text)))
		'(1 2 3)))

;what is known to be best of these, and it was never told
(defun bg-gone (&rest steps)
	; (bg-gone (point die) ...) -> men
	(reduce (lambda (men (at die)) (first (men-step men (men-opens) at die))) steps (men-opens)))
(assert-list-eq "it learnt which points to make as a game begins, and when to run" (list (bg-gone '(8 3) '(6 1)) (bg-gone '(8 4) '(6 2)) (bg-gone '(13 6) '(8 1)) (bg-gone '(8 5) '(6 3)) (bg-gone '(24 6) '(18 5)))
	(map (# (first (first (men-best bg_net (men-plays (men-opens) (men-opens) %0))))) '((3 1) (4 2) (6 1) (5 3) (6 5))))

;each side with one man left
(assert-list-eq "looked into: who has one man to throw off wins, and who can only win by two sixes loses 35 in 36, as the other then does" '(1000 -944)
	(map (# (n2i (* %0 1000.01f))) (list (men-look bg_net (bg-men '(1 1)) (bg-men '(1 1)) :nil) (men-look bg_net (bg-men '(23 1)) (bg-men '(1 1)) :t))))

;the same game again, after a little was learnt from how it ended. It is the one that is kept that plays, as one that knows
;nothing may play for ever
(defq bg_mind (tree-load (file-stream +think_net)) bg_model (game-model (first bg_mind)))
(bind '(bg_learnt bg_loss bg_throws) (game-learnt bg_model (second bg_mind) 0.002f 1f 5))
(assert-true "what it learns from a game leaves it less wrong of that game"
	(progn (bind '(& loss throws) (game-learnt bg_model bg_learnt 0f 1f 5)) (and (= throws bg_throws) (< loss bg_loss))))
