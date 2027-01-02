;;;;;;;;;;;;;;;;;;;
; dictionary object
;;;;;;;;;;;;;;;;;;;

(import "././files/urls.inc")

;module
(env-push)

(defq +letters "etaoinshrdlucmwfgypbvkjxqz"
	;how likely each slip is, in the steps of (:used)
	+slip_sound 7 +slip_doubled 5 +slip_turned 3 +slip_missing 3 +slip_extra 2 +slip_other 0
	;what is heard as the same
	+sounds ''(("f" "ph") ("ph" "f") ("f" "gh") ("k" "c") ("c" "k") ("k" "ck") ("s" "c") ("c" "s") ("j" "g") ("z" "s") ("x" "cks")
		("ie" "ei") ("ei" "ie") ("er" "re") ("er" "or") ("or" "er") ("er" "ar") ("ur" "er") ("shun" "tion") ("sion" "tion") ("tion" "sion")
		("ant" "ent") ("ent" "ant") ("ance" "ence") ("ence" "ance") ("able" "ible") ("ible" "able") ("n" "kn") ("r" "wr") ("ee" "ea") ("ea" "ee")
		("y" "ey") ("i" "y") ("y" "i") ("u" "ou") ("oo" "ou") ("ow" "ou") ("ise" "ice")))

(defun slips-sound (word)
	; (slips-sound word) -> (str ...)
	;a word with one of its sounds written the other way
	(reduce (lambda (out (as to))
			(each (lambda (((x x1)))
					(push out (cat (slice word 0 x) to (slice word x1 -1))))
				(substr word as))
			out)
		+sounds (list)))

(defun slips-in (word size over)
	; (slips-in word size over) -> (str ...)
	;each letter put in a word at each of its places, over the one there, or before it
	(defq out (list) at 0)
	(while (<= at (- size over))
		(defq before (slice word 0 at) after (slice word (+ at over) -1))
		(each (# (push out (cat before %0 after))) +letters)
		(++ at))
	out)

(defclass Dictionary (&optional num_buckets) :nil
	; (Dictionary [num_buckets]) -> dictionary
	(def this :word_set (Fset num_buckets) :word_list (list) :dirty :nil :word_used (Fmap num_buckets))

	(defmethod :insert_word (word)
		; (. dictionary :insert_word word) -> dictionary
		(. (get :word_set this) :insert word)
		(lower (:dirty :t))
		this)

	(defmethod :sort ()
		; (. dictionary :sort) -> dictionary
		(defq word_list (clear (get :word_list this)))
		(. (get :word_set this) :each (# (push word_list %0)))
		(sort word_list)
		(lower (:dirty :nil))
		this)

	(defmethod :words ()
		; (. dictionary :words) -> (word ...)
		;every word, in order, the same on every node, to be picked by number
		(if (get :dirty this) (. this :sort))
		(get :word_list this))

	(defmethod :load_words (stream least most)
		; (. dictionary :load_words stream least most) -> dictionary
		;the words of a stream's lines, lib/text/english.txt's, split at
		;spaces, of plain letters a to z only, neither shorter than least
		;nor longer than most
		(lines! (lambda (line)
				(task-slice)
				(each (lambda (word)
						(and (<= least (length word) most) (every (# (<= (const (code "a")) (code %0) (const (code "z")))) word)
							(. this :insert_word word)))
					(split line " "))
				;on to the next line, (lines!) stops at the first that gives more
				:nil)
			stream)
		this)

	(defmethod :pick (r)
		; (. dictionary :pick r) -> word
		;a word of a number r from 0 to 1, of the words in order, (:words),
		;so the word of a seed's number is the same on every node
		(defq words (. this :words))
		(elem-get words (n2i (floor (* r (n2d (length words)))))))

	(defmethod :find_matches (prefix)
		; (. dictionary :find_matches prefix) -> (word ...)
		(if (get :dirty this) (. this :sort))
		(raise :word_list (i :nil j 0 k (length word_list)))
		;bsearch
		(while (< j k)
			(setq i (>> (+ j k) 1))
			(if (starts-with prefix (elem-get word_list i))
				(setq k -1)
				(if (> (cmp prefix (elem-get word_list i)) 0)
					(setq j (inc i)) (setq k i))))
		;bounds
		(cond
			((= k -1)
				(setq j (some! (# (if (starts-with prefix %0) :nil (inc (!))))
						(list word_list) :nil i 0))
				(setq k (some! (# (if (starts-with prefix %0) :nil (!)))
						(list word_list) :nil i -1))
				(setd j 0 k -1)
				(slice word_list j k))
			((list))))

	(defmethod :extend (prefix)
		; (. dictionary :extend prefix) -> str
		;what every word a prefix starts goes on with, as far as they are all the same, "" if there is none. Of those
		;that have been met, (:count_words), if any has: words nobody writes would stop it short
		(defq words (. this :find_matches prefix) met (filter (# (> (. this :used %0) 0)) words))
		(if (nempty? met) (setq words met))
		(if (empty? words) "" (slice (first words) (length prefix) (url-ext-index words))))

	(defmethod :met ()
		; (. dictionary :met) -> (word ...)
		;every word that has been met, in the dictionary or not, in lower case
		(defq out (list))
		(. (get :word_used this) :each (lambda (key &ignore) (push out key)))
		out)

	(defmethod :count_words (stream)
		; (. dictionary :count_words stream) -> dictionary
		;how often each word is used in a text, for (:used) to go by. None is put in the dictionary
		(raise :word_used)
		(lines! (lambda (line)
				(task-slice)
				(each (# (. word_used :update %0 (# (if %0 (inc %0) 1)))) (split (to-lower line) +char_class_not_whole_word))
				:nil)
			stream)
		this)

	(defmethod :used (word)
		; (. dictionary :used word) -> num
		;how common a word is, 0 if it was not met, and one more each time twice as often
		(- 64 (nlz (ifn (. (get :word_used this) :find (to-lower word)) 0))))

	(defmethod :commonest (words)
		; (. dictionary :commonest words) -> words
		;the most used of them first, and of those alike the shorter
		(sort (cat words) (# (defq a (. this :used %0) b (. this :used %1))
				(if (= a b) (if (= (length %0) (length %1)) (cmp %0 %1) (- (length %0) (length %1))) (- b a)))))

	(defmethod :spell (word)
		; (. dictionary :spell word) -> (word ...)
		;the words a misspelt one may be, the likeliest first: those one slip away, a sound written another way, two
		;letters the wrong way round, one of a double or another left out, one too many, or another, and if there is none those two away. How
		;likely is by the slip and by how common the word is
		(raise :word_set)
		(defq found (list) tried (list word) turns 2)
		(while (and (> turns 0) (empty? found))
			(defq slips (Fset 1031))
			(each (lambda (from)
					(task-slice)
					(defq size (length from))
					(each (lambda ((kind words))
							(each (lambda (to)
									(unless (. slips :find to)
										(. slips :insert to)
										(if (. word_set :find to) (push found (list to (+ kind (. this :used to)))))))
								words))
						(list (list +slip_sound (slips-sound from))
							(list +slip_doubled (map! (# (cat (slice from 0 (inc (!))) (slice from (!) -1))) '() 0 size))
							(list +slip_turned (map! (# (cat (slice from 0 (!)) (slice from (inc (!)) (+ (!) 2)) (slice from (!) (inc (!))) (slice from (+ (!) 2) -1)))
								'() 0 (max 0 (dec size))))
							(list +slip_missing (slips-in from size 0))
							(list +slip_extra (map! (# (erase from (!) (inc (!)))) '() 0 size))
							(list +slip_other (slips-in from size 1)))))
				tried)
			(and (> (-- turns) 0) (empty? found)
				(. slips :each (# (push tried %0)))))
		(map (const first) (sort found (# (if (= (second %0) (second %1)) (cmp (first %0) (first %1)) (- (second %1) (second %0)))))))

	(defmethod :find_various (prefix &optional context)
		; (. dictionary :find_various prefix [context]) -> (word ...)
		(defq match (unique (map (# (cat prefix (slice %0 (length prefix) -1)))
					(reduce (const merge)
						(map (# (. this :find_matches %0))
							(merge (list prefix) (list (to-lower prefix) (to-upper prefix))))))))
		(if context
			(progn
				;create a frequency map of the context words
				(defq freq (Fmap 31))
				(each (# (. freq :update %0 (# (if %0 (inc %0) 1)))) context)
				;sort matches by frequency (descending), then alphabetically
				(sort match (#
						(defq fa (. freq :find %0) fb (. freq :find %1))
						(setd fa 0 fb 0)
						(if (= fa fb) (cmp %0 %1) (- fb fa)))))
			match)))

;module
(export-classes '(Dictionary))
(env-pop)
