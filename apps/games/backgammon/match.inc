;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon, a match, lib/table/match.inc: its rules, ./rules.inc, by the squares
; of a board. A move is one man gone by one die; a throw is one too, and so is that
; there is nothing one who has thrown can do. So a game is gone through, taken back
; and kept with its dice, and as they are all in the seed it begins from, a throw
; that is taken back is the same when it is made again.
;
; As text a game is its seed, #12, and its moves by the points of who makes them:
; 31: 8/5 6/5, a hit 13/8*, in from the bar bar/20, a man off 6/off, and no move, -.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/match.inc")
(import "./rules.inc")

;the squares: white's points by their number, at_off where white's men go off and at_bar their bar, black's the
;two after those, and where the dice are
(defq +at_points 24 +at_off_white 0 +at_bar_white 25 +at_bar_black 26 +at_off_black 27 +at_dice 28 +at_size 29
	;how high up in a pile a man is, over his square
	+at_up 5 +at_mask 0x1f
	;a move's die, over its squares, and of a throw the other one
	+move_die 16 +move_die_other 20 +move_die_mask 0xf)

;how it is: is black to move, each side's men, what dice are left, none if they are to be thrown, how many throws
;there were, and who made each move there was, by +made
(enums +mind 0
	(enum black white_men black_men dice throws made))
(defq +made_white "w" +made_black "b" +made_throw "-")

;how a game ends on the board: all of one side off, when the other has one off, none, or none and a man still on the
;bar or in the home of the one who won
(enums +ended +ended_size
	(enum won gammon backgammon))
(defq +ended_texts ''("" "Given up" "Drawn, by agreement" "All men off" "A gammon, worth two" "A backgammon, worth three"))

;a throw or no move, in the one place where there is no man
(defq +move_pass (+ +at_dice (<< +at_dice +move_to)))

(defun point-at (black point)
	; (point-at :t|:nil point) -> at
	;the square of a side's point
	(cond
		((not black) point)
		((= point +men_off) +at_off_black)
		((= point +men_bar) +at_bar_black)
		((- +men_bar point))))

(defun at-point (black at)
	; (at-point :t|:nil at) -> point
	(cond
		((not black) at)
		((= at +at_off_black) +men_off)
		((= at +at_bar_black) +men_bar)
		((- +men_bar at))))

(defun move-die (move) (logand (>> move +move_die) +move_die_mask))
(defun move-throw? (move) (and (= (table-move-from move) +at_dice) (/= move +move_pass)))
(defun move-throw (a b) (+ +move_pass (<< a +move_die) (<< b +move_die_other)))

(defun gone-by (black point die)
	; (gone-by :t|:nil point die) -> move
	(+ (point-at black point) (<< (point-at black (max +men_off (- point die))) +move_to) (<< die +move_die)))

(defun match-seed ()
	; (match-seed) -> num
	;for a game nobody has seen
	(inc (logand (logxor (pii-time) (random 0x7fffffff)) 0x7fffffff)))

(defclass Match () (Table-match 0)
	; (Match) -> match
	(. this :start 0 (list))

	(defmethod :start (from moves)
		; (. match :start seed moves) -> match
		;a game of those dice, of new ones if it is 0
		(.super this :start (if (= from 0) (match-seed) from) moves))

	(defmethod :set_up (from)
		; (. match :set_up seed) -> match
		;who has the higher of the first two dice begins, with those
		(bind '(white black) (dice-thrown from 0))
		(def this :mind (list (> black white) (men-opens) (men-opens) (list) 0 ""))
		this)

	(defmethod :sides ()
		; (. match :sides) -> (ours theirs)
		;the men of who is to move, and the other's
		(bind '(black white_men black_men &ignore) (get :mind this))
		(if black (list black_men white_men) (list white_men black_men)))

	(defmethod :make (move)
		; (. match :make move) -> match
		(bind '(black white_men black_men dice throws made) (get :mind this))
		(bind '(ours theirs) (. this :sides))
		(def this :mind (cond
			((= move +move_pass) (list (not black) white_men black_men (list) throws (cat made +made_throw)))
			((move-throw? move)
				(defq a (move-die move) b (logand (>> move +move_die_other) +move_die_mask))
				(list black white_men black_men (dice-all (list (max a b) (min a b))) (inc throws) (cat made +made_throw)))
			(:t (bind '(ours theirs &ignore) (men-step ours theirs (at-point black (table-move-from move)) (move-die move)))
				(setq dice (dice-less dice (move-die move)))
				;with no more to be done it is the other's turn
				(defq over (or (empty? dice) (= (elem-get ours +men_off) +men_many) (empty? (men-steps ours theirs dice))))
				(list (if over (not black) black) (if black theirs ours) (if black ours theirs) (if over (list) dice) throws
					(cat made (if black +made_black +made_white))))))
		this)

	(defmethod :moves ()
		; (. match :moves) -> (move ...)
		(bind '(black & & dice throws &ignore) (get :mind this))
		(bind '(ours theirs) (. this :sides))
		(cond
			((= (elem-get theirs +men_off) +men_many) (list))
			((empty? dice) (list (apply (const move-throw) (dice-thrown (get :from this) throws))))
			((empty? (defq steps (men-steps ours theirs dice))) (list +move_pass))
			((map (lambda ((point die)) (gone-by black point die)) steps))))

	(defmethod :text (move)
		; (. match :text move) -> str
		(cond
			((= move +move_pass) "-")
			((move-throw? move) (cat (str (move-die move)) (str (logand (>> move +move_die_other) +move_die_mask)) ":"))
			(:t (bind '(ours theirs) (. this :sides))
				(defq point (at-point (. this :black?) (table-move-from move)))
				(bind '(& & hit) (men-step ours theirs point (move-die move)))
				(cat (if (= point +men_bar) "bar" (str point)) "/" (if (<= (defq to (- point (move-die move))) +men_off) "off" (str to)) (if hit "*" "")))))

	(defmethod :how ()
		; (. match :how) -> +ended
		(bind '(ours theirs) (. this :sides))
		(cond
			((/= (elem-get theirs +men_off) +men_many) +ended_not)
			((> (elem-get ours +men_off) 0) +ended_won)
			((> (men-last ours) (const (- +at_points +men_home))) +ended_backgammon)
			(+ended_gammon)))

	(defmethod :lost? (ended)
		; (. match :lost? +ended) -> :t | :nil
		(or (= ended +ended_resigned) (>= ended +ended_won)))

	(defmethod :black? ()
		; (. match :black?) -> :t | :nil
		(first (get :mind this)))

	(defmethod :many (at)
		; (. match :many at) -> num
		;how many men there are on a square, of white's, or below 0 of black's
		(bind '(& white_men black_men &ignore) (get :mind this))
		(cond
			((<= +at_off_white at +at_bar_white)
				(defq many (elem-get white_men at))
				(if (and (<= 1 at +at_points) (= many 0)) (neg (elem-get black_men (- +men_bar at))) many))
			((<= at +at_off_black) (neg (elem-get black_men (at-point :t at))))
			(0)))

	(defmethod :man (at)
		; (. match :man at) -> man
		(defq many (. this :many at))
		(cond ((> many 0) 1) ((< many 0) (const (inc +man_black))) (0)))

	(defmethod :leaps (own man at)
		; (. match :leaps own man at) -> ()
		;every one goes over what is between
		'())

	(defmethod :men ()
		; (. match :men) -> ((own man at slot) ...)
		;each man by the pile he is in, and how high up in it: the one on top goes, and who comes is on top
		(defq piles (map! (const list) '() 0 +at_size) num 0 black :nil)
		(each (lambda (black)
				(each (lambda (many)
						(defq at (point-at black (!)))
						(times many (push (elem-get piles at) num) (++ num))) (men-opens)))
			'(:nil :t))
		(each! (lambda (move made)
				(unless (eql made +made_throw)
					(defq black (eql made +made_black) from (table-move-from move) to (table-move-to move) pile (elem-get piles to))
					;one of the other side's who was alone there goes to his bar
					(and (<= 1 to +at_points) (nempty? pile) (nql (>= (first pile) +men_many) black)
						(push (elem-get piles (if black +at_bar_white +at_bar_black)) (pop pile)))
					(push pile (pop (elem-get piles from)))))
			(list (get :moves this) (elem-get (get :mind this) +mind_made)))
		(defq out (list))
		(each (lambda (pile)
				(defq at (!))
				(each (# (push out (list %0 (if (>= %0 +men_many) (const (inc +man_black)) 1) (+ at (<< (!) +at_up)) 0))) pile)) piles)
		out)

	(defmethod :write ()
		; (. match :write) -> str
		(join (cat (list (cat "#" (str (get :from this)))) (get :texts this)
			(if (= (ifn (get :said this) +ended_not) +ended_resigned) (list (. this :result)) (list))) " "))

	(defmethod :read (text)
		; (. match :read text) -> :nil | word
		;a game as far as it can be read, and the word that is no move, if any
		(defq words (split text " ") seed 0 wrong :nil)
		(and (nempty? words) (starts-with "#" (first words)) (setq seed (str-to-num (rest (first words))) words (rest words)))
		(. this :start seed (list))
		(some (lambda (word)
				(cond
					((find word '("1-0" "0-1")) (. this :say +ended_resigned word) :t)
					((defq move (some (# (if (eql (. this :text %0) word) %0)) (get :legal this))) (. this :play move) :nil)
					(:t (setq wrong word))))
			words)
		wrong))
