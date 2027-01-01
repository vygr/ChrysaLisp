;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, the book: the moves that are played from a position at the start
; of a game, and what an opening is called, worked out from the lines of
; data/openings_*.tsv, the once, and kept by lib/files/cache.inc.
;
; A line is a name and its moves, so a move that many lines go through is
; one that is much played, and how many do is its weight. A book is
; columns of numbers, a row a move: the key of the position it is from,
; (getf mind +mind_key), the rows of one position together, the move, and
; its weight. And of each name the key of where its line comes to.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/files/cache.inc")
(import "lib/collections/tree.inc")
(import "./game.inc")

(enums +book 0
	(enum keys moves weights name_keys names))

;module
(env-push)

(defun book-files ()
	;a file of lines for each letter of an opening's code
	(defq root (path-to-file))
	(map (# (cat root "data/openings_" %0 ".tsv")) '("a" "b" "c" "d" "e")))

(defq +book_file (cat (path-to-file) "book.inc") +book_lines `',(book-files)
	;what the folder of what is kept may come to
	+book_kept 4000000
	;a move is played if so many lines go through it, and so much of the one most do
	+book_least 4 +book_part 8
	;no opening has a name further on than this
	+book_deep 40)

(defun book-read (texts)
	; (book-read texts) -> book
	;the book of some files of lines. The same start of a line is come to again and again, so the
	;move a word is from a position is looked up in full only the first time
	(defq mind (mind-new) rows (Fmap 4001) order (list) name_keys (nums) names (list))
	(each (lambda (text)
			;the first line says what the columns are
			(each! (lambda (line)
					(defq parts (split line "\t"))
					(when (= (length parts) 3)
						(if (= (% (!) 16) 0) (task-slice))
						(mind-set mind +fen_start)
						(each (lambda (word)
								(unless (eql (last word) ".")
									(defq key (getf mind +mind_key) at (cat (str key) " " word) row (. rows :find at))
									(unless row
										(. rows :insert at (setq row (list key (move-read mind (mind-moves mind) word) 0)))
										(push order row))
									(elem-set row 2 (inc (third row)))
									(mind-play mind (second row))))
							(split (third parts) " "))
						(push name_keys (getf mind +mind_key))
						(push names (second parts))))
				(list (split text "\n")) 1))
		texts)
	(sort order (# (if (= (first %0) (first %1)) (- (third %1) (third %0)) (if (< (first %0) (first %1)) -1 1))))
	(list (apply (const nums) (map (const first) order)) (apply (const nums) (map (const second) order))
		(apply (const nums) (map (const third) order)) name_keys (join names "\n")))

(defun book-made ()
	; (book-made) -> str
	;the bytes of the book, kept, or worked out and kept
	(cache-made "chess" "book" (cat (cache-imports +book_file) +book_lines)
		(lambda ()
			(defq out (string-stream (cat "")))
			(tree-save out (book-read (map (const load) +book_lines)) :nil :t)
			(str out))
		+book_kept))

(defun book-ready ()
	; (book-ready) -> :t
	;what a task of its own does, so the app has only to read it
	(book-made)
	:t)

(defun book-load ()
	; (book-load) -> book
	(defq book (tree-load (string-stream (book-made))))
	(push (most book) (split (last book) "\n")))

(defun book-moves (book mind)
	; (book-moves book mind) -> ((move weight) ...)
	;what is played from where a mind is, the most played first, () if it is not in the book
	(bind '(keys moves weights &ignore) book)
	(defq key (getf mind +mind_key) at (find key keys) out (list))
	(while (and at (< at (length keys)) (= (elem-get keys at) key))
		(push out (list (elem-get moves at) (elem-get weights at)))
		(++ at))
	out)

(defun book-pick (book mind)
	; (book-pick book mind) -> :nil | move
	;one of them, the more played the more often, and none that is seldom played at all: a line may
	;be a trap, named for who falls in it
	(defq most_by (ifn (second (first (defq all (book-moves book mind)))) 0)
		good (filter (# (>= (second %0) (max +book_least (/ most_by +book_part)))) all))
	(when (nempty? good)
		(defq left (random (reduce (# (+ %0 (second %1))) good 0)))
		(some (# (if (< (setq left (- left (second %0))) 0) (first %0))) good)))

(defun book-name (book fen moves at)
	; (book-name book fen moves at) -> :nil | str
	;what the opening of a game is called, of its first so many moves, by the furthest on of its
	;positions that has a name
	(enum-bind +book book name_keys names)
	(defq mind (mind-set (mind-new) fen) name :nil)
	(each! (lambda (move)
			(mind-play mind move)
			(if (defq n (find (getf mind +mind_key) name_keys)) (setq name (elem-get names n))))
		(list moves) 0 (min at +book_deep (length moves)))
	name)

;module
(export-symbols '(book-read book-ready book-load book-moves book-pick book-name))
(env-pop)
