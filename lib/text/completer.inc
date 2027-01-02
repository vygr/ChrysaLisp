;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a Tab does to a line being typed. What is before the cursor is filled in
; as far as there is only one way for it to go on: a path, if it has a / in it,
; else a word of a dictionary. Where the ways part the choices are given, words the
; commonest first, and the next Tabs put each in its place in turn. A word that
; no other begins with is taken to be misspelt, and the choices are those near it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././files/urls.inc")
(import "./dictionary.inc")

;module
(env-push)

;the least of a word there is to be, and how many choices are given
(defq +complete_least 2 +complete_most 8)

(defun word-cased (word as)
	; (word-cased word as) -> str
	;a word with a capital if what was typed has one
	(if (eql (defq head (slice as 0 1)) (to-lower head)) word (cat (to-upper (slice word 0 1)) (slice word 1 -1))))

(defclass Completer (dictionary) :nil
	; (Completer dictionary) -> completer
	(def this :words dictionary :text :nil :cursor 0 :from 0 :to 0 :choices (list) :at -1)

	(defmethod :put (text from to word choices at)
		; (. completer :put text from to word choices at) -> (text cursor choices at)
		;a word put in the line in the place of what is from one place to another, and what the next Tab is to go by
		(setq text (cat (slice text 0 from) word (slice text to -1)) to (+ from (length word)))
		(def this :text text :cursor to :from from :to to :choices choices :at at)
		(list text to choices at))

	(defmethod :tab (text cursor)
		; (. completer :tab text cursor) -> (text cursor choices at)
		;the line after a Tab, the choices there are, and which of them is in it, -1 if none is yet
		(raise :words :choices :at :from :to)
		(defq start (ifn (rfind " " (slice text 0 cursor)) 0) typed (slice text start cursor))
		(cond
			;another Tab with nothing typed since: the next of the choices
			((and (eql text (get :text this)) (= cursor (get :cursor this)) (nempty? choices))
				(setq at (% (inc at) (length choices)))
				(. this :put text from to (elem-get choices at) choices at))
			((and (defq at (rfind "/" typed)) (nempty? (defq part (slice typed at -1)
						;what begins with a . only if that was typed
						ways (sort (map (# (cat part %0)) (filter (# (or (nempty? part) (not (starts-with "." %0)))) (url-exts text cursor 1))) (const cmp)))))
				(. this :put text (+ start at) cursor (slice (first ways) 0 (url-ext-index ways)) (if (> (length ways) 1) ways (list)) -1))
			(:t ;the word alone, not what is round it
				(setq from cursor)
				(while (and (> from start) (not (bfind (elem-get text (dec from)) +char_class_not_whole_word))) (-- from))
				(defq word (slice text from cursor) low word)
				(cond
					((< (length word) +complete_least) (list text cursor (list) -1))
					(:t ;as it was typed, or without its capital
						(if (empty? (defq ways (. words :find_matches word)))
							(setq ways (. words :find_matches (setq low (to-lower word)))))
						(defq more (if (empty? ways) "" (. words :extend low)) at -1
							ways (map (# (word-cased %0 word)) (if (empty? ways)
								(progn (setq at 0) (. words :spell low))
								(. words :commonest ways))))
						(setq ways (slice ways 0 (min +complete_most (length ways))))
						(cond
							((empty? ways) (list text cursor (list) -1))
							;nothing begins so: the nearest there is
							((= at 0) (. this :put text from cursor (first ways) ways 0))
							(:t ;if that is a word itself the next Tab goes on from it
								(if (defq is (find (defq full (cat word more)) ways))
									(setq at 0 ways (cat (list full) (erase ways is (inc is)))))
								(. this :put text from cursor full (if (> (length ways) 1) ways (list)) at)))))))))

;module
(export-classes '(Completer))
(env-pop)
