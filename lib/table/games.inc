;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The games of a table as text, as those who play them write them, a PGN or a
; PDN: what is said of one and its moves, and a file of many as a list of them.
;
; A game of a list is where it is in its file and who played it, when, for what
; and how it ended: its moves are read when it is shown.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././text/searching.inc")

(enums +games 0
	(enum at extent white black result date event))

(defq +games_results ''("1-0" "0-1" "1/2-1/2" "*"))

;module
(env-push)

(defq +games_tags ''("White" "Black" "Result" "Date" "Event")
	;no more of a file than this are listed
	+games_most 500)

(defun games-words (text)
	; (games-words str) -> (tags words)
	;the first game of a text: what is said of it, a pmap, and its moves as they are written, how it
	;ended the last of them. What is told between them, {...} and ;..., other ways it might have gone,
	;(...), and marks, $1, are left out
	(defq tags (pmap) words (list) word "" deep 0 told :nil going :t)
	(some (lambda (line)
			(cond
				((and (= deep 0) (not told) (eql (first line) "["))
					;the tags of a game after this one
					(ifn (empty? words)
						:t
						(defq at (find " " line) from (find "\q" line) to (rfind "\q" line))
						(and at from to (< at from (dec to))
							(pinsert tags (slice line 1 at) (slice line (inc from) (dec to))))
						:nil))
				(:t (some (lambda (c)
							(cond
								(told (if (eql c "}") (setq told :nil)) :nil)
								;the rest of the line is told
								((eql c ";") :t)
								((find c "{()} \t\r")
									(and (= deep 0) (nempty? word) (push words word))
									(setq word "")
									(case c ("{" (setq told :t)) ("(" (++ deep)) (")" (setq deep (max 0 (dec deep)))))
									:nil)
								(:t (setq word (cat word c)) :nil)))
						line)
					(and (= deep 0) (nempty? word) (push words word))
					(setq word "")
					(and (nempty? words) (find (last words) +games_results) :t))))
		(split text "\n"))
	(list tags words))

(defun games-played (words games_read)
	; (games-played (word ...) lambda) -> (moves result wrong)
	;the moves of a game's words, each given to (games_read word), which gives the move it is and plays it, or
	;:nil; how it says it ended; and the first word that is no move there, :nil if all are
	(defq moves (list) result "*" wrong :nil)
	(some (lambda (word)
			;a number may stand against its move, 1.e4
			(defq dot (rfind "." word))
			(and dot (find (first word) "0123456789") (setq word (slice word dot -1)))
			(cond
				((or (empty? word) (eql (first word) "$") (every (# (find %0 "0123456789")) word)) :nil)
				((find word +games_results) (setq result word) :t)
				((defq move (games_read word)) (push moves move) :nil)
				(:t (setq wrong word))))
		words)
	(list moves result wrong))

(defun games-write (tags words)
	; (games-write tags (word ...)) -> str
	;a game as text, of lines no longer than 79, how it ended the last of its words
	(defq lines (map (# (cat "[" (first %0) " \q" (second %0) "\q]")) (partition tags 2)) line "")
	(push lines "")
	(each (lambda (word)
			(if (> (+ (length line) (length word) 1) 79) (setq lines (push lines line) line word)
				(setq line (if (empty? line) word (cat line " " word)))))
		words)
	(join (push lines line "") "\n"))

(defun games-split (text &optional name limit)
	; (games-split text [name limit]) -> ((at extent white black result date event) ...)
	;the games of a text, or those of them a player of that name is in, no more than so many, but those that
	;are not by the rules all know: another game with its men, or a start that is not the usual one of it. A
	;game begins at the first tag after what is not one. A line of what is told may begin with a [ too, a clock's, but
	;has no name and words in quotes
	(setq name (to-lower (ifn name "")) limit (ifn limit +games_most))
	(defq out (list) from 0 begun 0 tags (pmap) told :nil count 0
		done (lambda ()
			(and told (find (ifn (pfind tags "Variant") "Standard") '("Standard" "From Position" "Chess"))
				(or (empty? name) (some (# (found? (to-lower (ifn (pfind tags %0) "")) name)) '("White" "Black")))
				(push out (cat (list begun (- from begun)) (map (# (ifn (pfind tags %0) "?")) +games_tags))))
			(setq tags (pmap) told :nil begun from)))
	(while (and (< from (length text)) (< (length out) limit))
		(if (= (% (++ count) 256) 0) (task-slice))
		(defq end (ifn (find "\n" text from) (length text)) line (slice text from end))
		(cond
			((eql (first line) "[")
				(defq gap (find " " line) open (find "\q" line))
				(when (and gap open (< gap open))
					(if told (done))
					(if (<= open (- (defq shut (rfind "\q" line)) 2))
						(pinsert tags (slice line 1 gap) (slice line (inc open) (dec shut))))))
			((find (first line) '(:nil "\r")))
			(:t (setq told :t)))
		(setq from (min (length text) (inc end))))
	(if (< (length out) limit) (done))
	out)

(defun games-list (file &optional name limit)
	; (games-list file [name limit]) -> :nil | games
	;of a file, (games-split), :nil if it is not there
	(if (defq text (load file)) (games-split text name limit)))

(defun games-keep (file text)
	; (games-keep file text)
	;a file of games kept, whole or not at all, as it may be read meanwhile
	(save text (defq part (cat file ".part")))
	(pii-rename part file))

(defun games-one (file game)
	; (games-one file game) -> :nil | str
	;the PGN of a game of a file's list, :nil if that is no more as it was
	(bind '(at extent &ignore) game)
	(and (defq text (load file)) (<= (+ at extent) (length text)) (slice text at (+ at extent))))

(defun games-name (player)
	; (games-name player) -> str
	;a player as said in a line, the last name alone of one written last name first
	(if (defq at (find "," player)) (slice player 0 at) player))

(defun games-year (date)
	; (games-year date) -> str
	;the year of a PGN's date, "" if it is not known
	(if (and (>= (length date) 4) (not (some! (# (not (find %0 "0123456789"))) (list date) :nil 0 4))) (slice date 0 4) ""))

(defun games-said (white black date event)
	; (games-said white black date event) -> str
	;a game in a line
	(cat (games-name white) " - " (games-name black)
		(if (eql (defq year (games-year date)) "") "" (cat ", " year))
		(if (find event '("?" "")) "" (cat ", " event))))

;module
(export-symbols '(games-words games-played games-write games-split games-list games-keep games-one games-said))
(env-pop)
