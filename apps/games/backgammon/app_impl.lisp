(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/table/play.inc")
(import "service/audio/app.inc")
(import "./match.inc")
(import "./board.inc")
(import "./dice.inc")
(import "./think.inc")

(table-window "Backgammon" :none)

(defq
	;the field, the dice and their pips of each set, lib/table/sets.inc
	+fields ''((:green_marble :ivory :onyx) (:slate :ivory :ebony) (:granite :white_enamel :black_enamel)
		(:rosewood :gold :black_enamel) (:slate :ivory :black_enamel) (:green_marble :ivory :ebony))
	+recordings ''((:die "knocks/wood") (:man "knocks/wood"))
	;how long after the first die of a throw the other goes
	+die_after 80000
	;how long after one of a game that plays itself the next move is made
	+step_time 900000)

(defclass Backgammon () (Table-game "Backgammon" 100)
	; (Backgammon) -> game
	(def this :ended_texts +ended_texts :sounds (Sounds +recordings) :taken (list)
		;white's two dice and then black's, each a (+die), as they wait
		:dice (map (# (list (inc %0) :nil (die-waits (> %0 1) (logand %0 1) (inc %0)) 0 0 :nil)) '(0 1 2 3)) :seen :nil)

	(defmethod :board ()
		; (. game :board) -> board
		(Board))

	(defmethod :thinker (task_mbox reply_mbox)
		; (. game :thinker task_mbox reply_mbox) -> think
		(Think task_mbox reply_mbox))

	(defmethod :open ()
		; (. game :open)
		(setq match (Match)))

	(defmethod :close ()
		; (. game :close)
		(. (get :sounds this) :close))

	(defmethod :stuffs (num)
		; (. game :stuffs num) -> (name ...)
		;in the first set both sides are of crystal, and told by what is let in, as in Draughts
		(defq row (elem-get *table_sets* num))
		(enum-bind +set row white white_trim black black_trim)
		(if (= num 0) '(:crystal :gold :pearl :crystal :gold :onyx) (list white white_trim white black black_trim black)))

	(defmethod :materials (num lamp_on)
		; (. game :materials num :t|:nil) -> (name ...)
		(cat (.super this :materials num lamp_on) (elem-get +fields num)))

	(defmethod :auto_time ()
		; (. game :auto_time) -> us
		+step_time)

	(defmethod :man_box (at man)
		; (. game :man_box at man) -> (lo hi)
		;all the pile
		(defq many (abs (. match :many at)) half (const (doubles +man_half 0d +man_half)) a (. board :place at) b (. board :place (+ at (<< (dec (min many +men_row)) +at_up))))
		(list (nums-sub (nums-min a b) half) (nums-add (nums-add (nums-max a b) half) (doubles 0d (* +man_high (n2d (inc (/ (dec many) +men_row)))) 0d))))

	(defmethod :throw? ()
		; (. game :throw?) -> :t | :nil
		;is what is to be done a throw, or to go on as there is no move
		(and (nempty? (defq legal (get :legal match))) (= (table-move-from (first legal)) +at_dice)))

	(defmethod :pressed (at)
		; (. game :pressed at) -> :t | :nil
		;anywhere on the board throws
		(when (. this :throw?)
			(table-move (first (get :legal match)))
			:t))

	(defmethod :key (key)
		; (. game :key scode) -> :t | :nil
		(when (and (= key +sc_space) (nor glide (table-ended?)) (= (table-side-by) +by_person))
			(. this :pressed :nil)
			:t))

	(defmethod :known ()
		; (. game :known) -> :nil | move
		(defq legal (get :legal match))
		(if (or (. this :throw?) (= (length legal) 1)) (first legal)))

	(defmethod :undo ()
		; (. game :undo) -> :t
		;back to before the last man a person moved, and what the machine did since with him
		(defq made (elem-get (get :mind match) +mind_made) people (if (find +by_person sides) (filter identity (map (# (if (= %0 +by_person) %1)) sides (list +made_white +made_black))) (list +made_white +made_black))
			at (dec (length made)))
		(while (and (>= at 0) (not (find (elem-get made at) people))) (-- at))
		(when (>= at 0)
			(def this :taken (push (if (empty? (get :undone match)) (list) (get :taken this)) (- (length made) at)))
			(. match :undo (- (length made) at))
			(table-go))
		:t)

	(defmethod :redo ()
		; (. game :redo) -> :t
		(when (nempty? (get :undone match))
			(times (ifn (pop (get :taken this)) 1) (. match :redo))
			(table-go))
		:t)

	(defmethod :heard (name us loud pitch)
		; (. game :heard :name us volume pitch)
		;a sound so long from now, no two quite alike
		(. (get :sounds this) :play name :delay (n2q (/ (n2d us) +double_second)) :volume loud :pitch (+ pitch (/ (n2q (random 100)) 600.0))))

	(defmethod :rattle (after)
		; (. game :rattle us)
		;a die thrown so long from now, heard as it comes down each time, the lower it came from the less
		(each (lambda ((till &ignore) loud) (. this :heard :die (+ after (n2i (* till (const (n2d +die_time))))) loud 1.7))
			+die_bounces '(0.5 0.38 0.2 0.1)))

	(defmethod :go ()
		; (. game :go) -> :t
		;the men, and the dice: those left to be used lie on the board, and the rest wait
		(table-go-men)
		(if glide (each (lambda ((& & & & began takes &ignore)) (. this :heard :man (- (+ began takes) (pii-time)) 0.5 0.95)) glide))
		(bind '(black & & left throws &ignore) (get :mind match))
		(defq now (pii-time) at (get :at match) moves (get :moves match) last_throw (rsome (# (if (move-throw? %0) %0)) (slice moves 0 at))
			just (and (> at 0) (move-throw? (elem-get moves (dec at)))) faces (if last_throw (list (move-die last_throw) (logand (>> last_throw +move_die_other) +move_die_mask)) (list 1 1))
			double (= (first faces) (second faces)) seen (get :seen this))
		(def this :seen :t :dice (map (lambda (die)
			(defq num (logand (!) 1) theirs (eql black (> (!) 1)) face (elem-get faces num)
				lies (and theirs (if double (> (/ (inc (length left)) 2) num) (find face left)))
				to (if lies (die-lies (get :from match) throws num face) (die-waits (> (!) 1) num (elem-get die +die_face))))
			(cond
				((eql (str to) (str (elem-get die +die_to))) die)
				((not seen) (list (if lies face (elem-get die +die_face)) :nil to 0 0 :nil))
				(:t (defq from (die-at die now) thrown (and lies just (> (first (first from)) (const (n2d +half_out)))) began (+ now (* num +die_after)))
					(if thrown (. this :rattle (- began now)))
					(list (if lies face (elem-get die +die_face)) from to began (if thrown +die_time +die_back_time) thrown)))) (get :dice this)))
		:t)

	(defmethod :put ()
		; (. game :put) -> :t
		(defq now (pii-time) dice (get :dice this))
		(def board :dice (map (# (die-at %0 now)) dice))
		(table-put-men)
		;it goes on for as long as a die does
		(and (not glide) (some (# (die-going? %0 now)) dice) (setq glide (list)))
		:t)

	(defmethod :lately (texts at)
		; (. game :lately (str ...) at) -> str
		;the last throw and what was done with it, and the one before
		(defq from at throws 0)
		(while (and (> from 0) (< throws 2)) (if (ends-with ":" (elem-get texts (-- from))) (++ throws)))
		(join (slice texts from at) " "))

	(defmethod :stands (ended black)
		; (. game :stands +ended :t|:nil) -> str
		(defq who (if black "Black" "White") legal (get :legal match))
		(cond
			((/= ended +ended_not) (.super this :stands ended black))
			((= (first legal) +move_pass) (cat who " can not move"))
			((. this :throw?) (cat who " to throw"))
			((cat who " to play " (join (map (const str) (elem-get (get :mind match) +mind_dice)) " "))))))

(defun main ()
	(table-main (Backgammon)))
