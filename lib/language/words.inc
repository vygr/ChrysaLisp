;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; text as the tokens a language model has of it, and back. A token is a
; few bytes, a word, a part of one or a mark, and its number is how soon it
; was come to as the tokens were made, two of those there were joined.
;
; So a text is cut into pieces, a word with the space before it, a digit,
; a run of marks or of space, and in each piece the two next to one another
; that make the token of the least number are joined, over and over.
;
; The tokens are looked up by a hash of their bytes, in a table made from
; the model's vocab.json the once and kept, cache/language/
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././collections/tree.inc")
(import "././files/cache.inc")
(import "././net/json.inc")

;module
(env-push)

(defq
	;the table has two to this many places, each a hash and the number of a token, -1 none
	+words_power 19 +words_places (<< 1 +words_power) +words_mask (dec +words_places)
	;as much of it is kept, and so many pieces that were met are known without being looked at again
	+words_cache (* 768 1024 1024) +words_met 4096
	;the letters, the digits, the spaces, the ends of lines, and marks, of ASCII, as char classes
	+words_letters (char-class "A-Za-z") +words_digits (char-class "0-9") +words_spaces (char-class " \t\r\n\x0B\x0C") +words_ends (char-class "\r\n")
	+words_marks (char-class "!-/:-@[-`{-~\x00-\x08\x0E-\x1F\x7F")
	;the ends of words that are cut off them
	+words_tails ''("'s" "'t" "'re" "'ve" "'m" "'ll" "'d"))

;what characters past ASCII are, where they are not letters: from, to, and the kind
(enums +kind 0
	(enum letter digit space mark))
(defq +words_kinds `'(
	(0x80 0x84 ,+kind_mark) (0x85 0x85 ,+kind_space) (0x86 0x9f ,+kind_mark) (0xa0 0xa0 ,+kind_space) (0xa1 0xa9 ,+kind_mark)
	(0xab 0xb1 ,+kind_mark) (0xb2 0xb3 ,+kind_digit) (0xb4 0xb4 ,+kind_mark) (0xb6 0xb8 ,+kind_mark) (0xb9 0xb9 ,+kind_digit)
	(0xbb 0xbb ,+kind_mark) (0xbc 0xbe ,+kind_digit) (0xbf 0xbf ,+kind_mark) (0xd7 0xd7 ,+kind_mark) (0xf7 0xf7 ,+kind_mark)
	(0x2c2 0x2c5 ,+kind_mark) (0x660 0x669 ,+kind_digit) (0x6f0 0x6f9 ,+kind_digit) (0x966 0x96f ,+kind_digit)
	(0x1680 0x1680 ,+kind_space) (0x2000 0x200a ,+kind_space) (0x200b 0x2027 ,+kind_mark) (0x2028 0x2029 ,+kind_space)
	(0x202a 0x202e ,+kind_mark) (0x202f 0x202f ,+kind_space) (0x2030 0x205e ,+kind_mark) (0x205f 0x205f ,+kind_space) (0x2060 0x206f ,+kind_mark)
	(0x2070 0x2070 ,+kind_digit) (0x2074 0x2079 ,+kind_digit) (0x207a 0x207e ,+kind_mark) (0x2080 0x2089 ,+kind_digit) (0x208a 0x208e ,+kind_mark)
	(0x20a0 0x20cf ,+kind_mark) (0x2100 0x2101 ,+kind_mark) (0x2103 0x2106 ,+kind_mark) (0x2108 0x2109 ,+kind_mark) (0x2116 0x2118 ,+kind_mark)
	(0x2120 0x2123 ,+kind_mark) (0x2150 0x2189 ,+kind_digit) (0x218a 0x245f ,+kind_mark) (0x2460 0x249b ,+kind_digit) (0x249c 0x24e9 ,+kind_mark)
	(0x24ea 0x24ff ,+kind_digit) (0x2500 0x2775 ,+kind_mark) (0x2776 0x2793 ,+kind_digit) (0x2794 0x2bff ,+kind_mark) (0x3000 0x3000 ,+kind_space)
	(0x3001 0x3004 ,+kind_mark) (0x3008 0x3020 ,+kind_mark) (0x3021 0x3029 ,+kind_digit) (0x3030 0x3030 ,+kind_mark) (0xfe10 0xfe19 ,+kind_mark)
	(0xfe30 0xfe6b ,+kind_mark) (0xfeff 0xfeff ,+kind_mark) (0xff01 0xff0f ,+kind_mark) (0xff10 0xff19 ,+kind_digit) (0xff1a 0xff20 ,+kind_mark)
	(0xff3b 0xff40 ,+kind_mark) (0xff5b 0xff65 ,+kind_mark) (0xfff9 0xffff ,+kind_mark) (0x1d7ce 0x1d7ff ,+kind_digit) (0x1f000 0x1faff ,+kind_mark)))

(defun utf8-code (text i)
	; (utf8-code str i) -> (code bytes)
	;the character at i, and how many bytes it is. What is no part of one is a byte by itself
	(defq c (code text 1 i) n (cond ((< c 0xc2) 1) ((< c 0xe0) 2) ((< c 0xf0) 3) ((< c 0xf5) 4) (1)) left (- (length text) i)
		more (# (logand (code text 1 (+ i %0)) 0x3f)))
	(cond
		((or (= n 1) (< left n)) (list c 1))
		((= n 2) (list (logior (<< (logand c 0x1f) 6) (more 1)) n))
		((= n 3) (list (logior (<< (logand c 0xf) 12) (<< (more 1) 6) (more 2)) n))
		((list (logior (<< (logand c 7) 18) (<< (more 1) 12) (<< (more 2) 6) (more 3)) n))))

(defun words-kind (text i)
	; (words-kind str i) -> (kind bytes)
	(defq c (slice text i (inc i)))
	(cond
		((find c +words_letters) (list +kind_letter 1))
		((find c +words_digits) (list +kind_digit 1))
		((find c +words_spaces) (list +kind_space 1))
		((< (code c) 0x80) (list +kind_mark 1))
		(:t (bind '(c n) (utf8-code text i))
			(list (ifn (some (lambda ((from to kind)) (if (<= from c to) kind)) +words_kinds) +kind_letter) n))))

(defun words-run (text i kind ascii)
	; (words-run str i kind char_class) -> i
	;where a run of a kind ends
	(defq end (length text) going :t)
	(while (and going (< (setq i (bskip ascii text i)) end))
		(bind '(found n) (words-kind text i))
		(if (and (= found kind) (>= (code text 1 i) 0x80)) (setq i (+ i n)) (setq going :nil)))
	i)

(defun words-next (text i)
	; (words-next str i) -> i
	;where the piece that begins at i ends
	(defq end (length text))
	(bind '(kind n) (words-kind text i))
	(defq after (+ i n) c (slice text i (inc i)) then (if (< after end) (words-kind text after)))
	(cond
		((and (eql c "'") (defq tail (some (# (if (eql (to-lower (slice text i (min end (+ i (length %0))))) %0) %0)) +words_tails)))
			(+ i (length tail)))
		((= kind +kind_letter) (words-run text i +kind_letter +words_letters))
		((= kind +kind_digit) after)
		;any one thing but the end of a line goes with the letters after it, and a space with the marks
		((and then (= (first then) +kind_letter) (not (find c +words_ends))) (words-run text after +kind_letter +words_letters))
		((or (= kind +kind_mark) (and (eql c " ") then (= (first then) +kind_mark)))
			(bskip +words_ends text (words-run text after +kind_mark +words_marks)))
		(:t ;space, to the last end of a line in it, else all but what goes with what is next
			(defq to (words-run text i +kind_space +words_spaces) last_end (rbskipn +words_ends text to))
			(cond
				((> last_end i) last_end)
				((or (= to end) (= to after)) to)
				(:t (defq before i) (while (< (+ before (second (words-kind text before))) to) (setq before (+ before (second (words-kind text before)))))
					before)))))

(defun rest-at (text what from)
	; (rest-at str str num) -> num
	;where the first of it from there on ends
	(defq i from size (length what))
	(while (nql (slice text i (+ i size)) what) (setq i (bskipn (first what) text (inc i))))
	(+ i size))

(defun words-table (file)
	; (words-table path) -> str
	;the tokens of a vocab.json made what is kept: their bytes one after another, where each is, and the table
	(defq table (fill (nums) (* 2 +words_places) -1) at (nums 0) parts (list) blocks (list) size 0
		;the bytes that are not written as themselves are written as the characters past those, in turn
		bytes (reduce (# (if (or (<= 0x21 %1 0x7e) (<= 0xa1 %1 0xac) (<= 0xae %1 0xff)) %0 (push %0 (char %1)))) (map! (const !) '() 0 256) (list)))
	(lines! (lambda (line)
			(when (defq start (find "\q" line))
				(defq token (slice line (inc start) (dec (rfind "\q" line))) out (list) i 0 end (length token))
				(while (< i end)
					(defq c (code token 1 i))
					(cond
						((= c 0x5c)
							(push out (slice token (inc i) (+ i 2)))
							(setq i (+ i 2)))
						((< c 0x80)
							(defq to i)
							(while (and (< (++ to) end) (< (code token 1 to) 0x80) (/= (code token 1 to) 0x5c)))
							(push out (slice token i to))
							(setq i to))
						(:t (bind '(c n) (utf8-code token i))
							(push out (if (< c 0x100) (char c) (elem-get bytes (- c 0x100))))
							(setq i (+ i n)))))
				(defq token (apply (const cat) out) key (hash token) place (logand key +words_mask))
				(while (/= (elem-get table (inc (* place 2))) -1) (setq place (logand (inc place) +words_mask)))
				(elem-set table (* place 2) key)
				(elem-set table (inc (* place 2)) (dec (length at)))
				(push parts token)
				(push at (setq size (+ size (length token))))
				(when (> (length parts) 1023)
					(task-slice)
					(push blocks (apply (const cat) parts))
					(clear parts)))
			:nil) (file-stream file))
	(tree-save (defq out (memory-stream)) (list (apply (const cat) (cat blocks parts)) at table) '() :t)
	(stream-seek out 0 +from_start)
	(read-blk out (* 32 1024 1024)))

(defclass Words (folder) :nil
	; (Words path) -> words
	;the tokens of the model whose vocab.json and tokenizer.json are in a folder
	(defq words_from (cat folder "/vocab.json") info (pii-fstat words_from))
	(unless info (throw "No words of a model there !" folder))
	(bind '(bytes at table) (tree-load (string-stream (cache-made "language" (str "words" info) '("lib/language/words.inc")
		(lambda () (words-table words_from)) +words_cache))))
	(def this :bytes bytes :at at :table table :met (Fmap 511) :count 0 :named (Fmap 31) :names (Fmap 31))
	;those that are no text, by their names
	(defq all (load (cat folder "/tokenizer.json")) from (rest-at all "\qadded_tokens\q:" 0))
	(each (lambda (token)
			(. (get :named this) :insert (sym (pfind token :content)) (pfind token :id))
			(. (get :names this) :insert (pfind token :id) (pfind token :content)))
		(json-to-tre (slice all from (rest-at all "]" from))))

	(defmethod :token (bytes)
		; (. words :token str) -> :nil | num
		;the token that is just these bytes
		(raise :table)
		(defq key (hash bytes) place (logand key +words_mask) id 0)
		;another may have the same hash
		(while (and (/= (setq id (elem-get table (inc (* place 2)))) -1)
				(or (/= (elem-get table (* place 2)) key) (nql (. this :bytes_of id) bytes)))
			(setq place (logand (inc place) +words_mask)))
		(if (/= id -1) id))

	(defmethod :name (name)
		; (. words :name sym) -> num
		;one that is no text, by its name
		(. (get :named this) :find name))

	(defmethod :joined (piece)
		; (. words :joined str) -> (num ...)
		;a piece that is no one token: its bytes, the two that make the least joined till none do
		(defq parts (map (const identity) piece) least 0 best 0)
		(while least
			(setq least :nil)
			(each (lambda (a b)
					(defq id (. this :token (cat a b)))
					(and id (or (not least) (< id least)) (setq least id best (!)))) parts (rest parts))
			(if least (setq parts (cat (slice parts 0 best) (list (cat (elem-get parts best) (elem-get parts (inc best)))) (slice parts (+ best 2) -1)))))
		(map (# (. this :token %0)) parts))

	(defmethod :piece (piece)
		; (. words :piece str) -> (num ...)
		;a piece as tokens, kept for when it is met again
		(defq met (get :met this) key (sym piece))
		(cond
			((. met :find key))
			(:t (defq ids (if (defq whole (. this :token piece)) (list whole) (. this :joined piece)))
				(when (> (def this :count (inc (get :count this))) +words_met)
					(def this :met (setq met (Fmap 511)) :count 0))
				(. met :insert key ids)
				ids)))

	(defmethod :ids (text)
		; (. words :ids str) -> (num ...)
		;a text as tokens, none of them one that is no text
		(defq i 0 end (length text) out (list))
		(while (< i end)
			(defq to (words-next text i))
			(each (# (push out %0)) (. this :piece (slice text i to)))
			(setq i to)
			(task-slice))
		out)

	(defmethod :bytes_of (id)
		; (. words :bytes_of num) -> str
		;what a token is, "" of one that is no text
		(raise :at :bytes)
		(if (< id (dec (length at))) (slice bytes (elem-get at id) (elem-get at (inc id))) ""))

	(defmethod :text (ids)
		; (. words :text (num ...)) -> str
		(apply (const cat) (cat (list "" "") (map (# (. this :bytes_of %0)) ids)))))

;module
(export-symbols '(words-next))
(export-classes '(Words))
(env-pop)
