;;;;;;;;;;;;;;;;;;;
; dictionary object
;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(defclass Dictionary (&optional num_buckets) :nil
	; (Dictionary [num_buckets]) -> dictionary
	(def this :word_set (Fset num_buckets) :word_list (list) :dirty :nil)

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
