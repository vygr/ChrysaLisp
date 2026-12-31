;;;;;;;;;;;;;;;;;;;
; pattern searching
;;;;;;;;;;;;;;;;;;;

(import "./charclass.inc")
(import "./regexp.inc")

;module
(env-push)

(defq +regexp (Regexp 11))

(defun found? (_t _p)
	; (found? text substr) -> :t | :nil
	;the text as it is, every character itself; an empty one is never found
	(. +regexp :match? _t (. +regexp :literal _p)))

(defun substr (_t _p)
	; (substr text substr) -> matches
	;the text as it is, every character itself; an empty one is never found
	(. +regexp :search _t (. +regexp :literal _p)))

(defun match? (_t _p)
	; (match? text regexp) -> :t | :nil
	(. +regexp :match? _t _p))

(defun matches (_t _p)
	; (matches text regexp) -> matches
	(. +regexp :search _t _p))

(defun matches-lines (_l _p)
	; (matches-lines lines regexp) -> (matches ...)
	;the matches of each line, as matches gives them, every line in one call
	(. +regexp :search_lines _l _p))

(defun read-lines (stream size)
	; (read-lines stream size) -> :nil | text
	;the next lines of a stream, whole, some size bytes of them, the line
	;feed of the last left out, :nil at its end
	(when (defq text (read-blk stream size))
		(cond
			((defq more (read-line stream)) (cat text more))
			((ends-with "\n" text) (most text))
			(text))))

(defun lines-matching (text meta)
	; (lines-matching text meta) -> (start end ...)
	;where each line of a text is that a pattern made for lines matches, a
	;(query) given lines. The text is searched as one, for what every match
	;holds if that is known, and only a line with that in it is looked at
	(defq out (nums) edge -1 size (length text) held (if meta (last meta) "")
		line-at (lambda (found)
			;the line of a match, if not the one before's
			(when (> (defq at (first (first found))) edge)
				(setq edge (ifn (find "\n" text at) size))
				(ifn (rfind "\n" text at) 0))))
	(cond
		((nil? meta))
		((match? "" meta)
			;one that may match nothing at all does so at every character
			(defq start 0)
			(while (<= start size)
				(setq edge (ifn (find "\n" text start) size))
				(if (match? (slice text start edge) meta) (push out start edge))
				(setq start (inc edge))))
		((> (length held) 1)
			(each (lambda (found)
					(and (defq start (line-at found)) (match? (slice text start edge) meta)
						(push out start edge)))
				(substr text held)))
		((each (lambda (found) (if (defq start (line-at found)) (push out start edge)))
			(matches text meta))))
	out)

(defun regexp-lower (pattern)
	; (regexp-lower pattern) -> pattern
	;a regexp for a text in lower case. An escape stays the one it was, \S
	;is not \s, but \u, a letter of no case is \l
	(defq esc :nil out (list ""))
	(each (lambda (c)
			(cond
				((not esc) (if (eql c "\\") (setq esc :t) (push out (to-lower c))))
				(:t (setq esc :nil)
					(push out (cond
						((eql c "u") "\\l")
						((or (find c "SDWB") (eql c (to-lower c))) (cat "\\" c))
						((to-lower c))))))) pattern)
	(apply (const cat) (push out (if esc "\\" ""))))

(defun query (_p _w _x _i &optional _l)
	; (query pattern whole_words regexp ignore_case [lines]) -> (meta pattern)
	;the pattern made ready for match?, matches and matches-lines: a regexp
	;compiled, whole words a plain pattern escaped and compiled with its
	;word edges, plain text as it is by :literal. An empty pattern stays
	;empty, as a regexp it matches as it would without, as plain text nothing.
	;Given lines, it is for (lines-matching), no match over a line's end
	(if _i (setq _p (if _x (regexp-lower _p) (to-lower _p))))
	(if (eql _p "") (setq _w :nil))
	(and _w (not _x)
		(setq _p (escape-regexp _p)))
	(list
		(cond
			(_w (. +regexp :compile _p :t _l))
			(_x (. +regexp :compile _p :nil _l))
			((and _l (nql _p "")) (. +regexp :compile (escape-regexp _p) :nil _l))
			((. +regexp :literal _p)))
		(if _w (cat "!(" _p ")!") _p)))

(defun replace-compile (rep_str)
	; (replace-compile rep_str) -> (p_nums z_nums c_map rep_str)
	; memoize the compilation. atomic due to cooperative scheduling.
	(memoize rep_str (progn
			; build the pattern mask vector
			(defq c_map (list) last_idx 0 z_nums (nums)
				p_nums (reduce (lambda (p_nums ((ms me) &ignore))
						; literal pattern part
						(push p_nums 0 0 last_idx ms)
						; capture group hole (0 0 0 0)
						; we record the vector offset and the group number
						; for runtime patching
						(defq group (str-to-num (slice rep_str (inc ms) me)))
						(push c_map (list (length p_nums) group))
						(setq last_idx me)
						(push p_nums 0 0 0 0))
					(matches rep_str "\\$(\\d+)") (nums)))
			; final literal tail
			(push p_nums 0 0 last_idx -1)
			; build the zero template vector for fast runtime cloning
			(times (length p_nums) (push z_nums 0))
			(list p_nums z_nums c_map rep_str)) 11))

(defun replace-matches (text match_lst compiled)
	; (replace-matches text matches compiled|rep_str) -> text
	;with nothing matched the text is given back as it is, which also
	;covers an empty text, that has no parts to splice
	(if (empty? match_lst) text
		(if (str? compiled) (setq compiled (replace-compile compiled)))
		(bind '(p_nums z_nums c_map rep_str) compiled)
		; pre-allocate parts list to avoid resizing
		; max items: 2 per match (intervening text + replacement) + 1 tail
		(defq parts (cap (inc (* 2 (length match_lst))) (list)) last_pos 0)
		(each (lambda (match)
				; match group 0 is always the full match bounds
				(bind '((ms me) &ignore) match)
				; preserve text between matches
				(if (> ms last_pos) (push parts (nums last_pos ms 0 0)))
				; clone the zero template
				(defq t_nums (cat z_nums))
				; patch capture group indices
				(each (lambda ((offset group_idx))
						; SAFETY: only patch if the group actually exists in this match result
						;a group that took no part in the match, (-1 -1), leaves the
						;hole empty
						(when (< group_idx (length match))
							(bind '(gs ge) (elem-get match group_idx))
							(when (>= gs 0)
								(elem-set t_nums offset gs)
								(elem-set t_nums (inc offset) ge)))) c_map)
				; merge pattern mask and text data and push to list
				(push parts (nums-add p_nums t_nums))
				(setq last_pos me)) match_lst)
		; preserve tail text
		(if (< last_pos (length text)) (push parts (nums last_pos -1)))
		; perform the atomic splice using the concatenated index vectors
		(splice text rep_str (apply (const cat) parts))))

(defun replace-edits (text match_lst compiled)
	; (replace-edits text matches compiled|rep_str) -> ((start end rep_str) ...)
	; returns a list of edit operations compatible with Editor buffers
	(if (str? compiled) (setq compiled (replace-compile compiled)))
	(bind '(p_nums z_nums c_map rep_str) compiled)
	(map (lambda (match)
			(defq t_nums (cat z_nums))
			(each (lambda ((offset group_idx))
					(when (< group_idx (length match))
						(bind '(gs ge) (elem-get match group_idx))
						(when (>= gs 0)
							(elem-set t_nums offset gs)
							(elem-set t_nums (inc offset) ge)))) c_map)
			(list (first (first match)) (second (first match))
				(splice text rep_str (nums-add p_nums t_nums)))) match_lst))

(defun replace-str-edits (text pattern compiled)
	; (replace-str-edits text pattern compiled|rep_str) -> ((start end rep_str) ...)
	(replace-edits text (substr text pattern) compiled))

(defun replace-regex (text pattern compiled)
	; (replace-regex text pattern compiled|rep_str) -> text
	(replace-matches text (matches text pattern) compiled))

(defun replace-str (text pattern compiled)
	; (replace-str text pattern compiled|rep_str) -> text
	; substr returns a list of matches, each match is a list containing just ((start end))
	; this works perfectly with $0 in replace-matches
	(replace-matches text (substr text pattern) compiled))

;module
(export-symbols '(found? match? substr matches matches-lines read-lines lines-matching query replace-compile
		replace-matches replace-edits replace-str-edits
		replace-regex replace-str))
(env-pop)
