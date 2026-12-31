(import "lib/task/options.inc")
(import "lib/task/cmd.inc")
(import "service/lock/app.inc")

;how many bytes of a file are searched at a time, read straight from the
;host, and how long the node is held for, some 2ms at the worst on an M4
(defq +grep_block 131072)

(defq usage `(
(("-h" "--help")
"Usage: grep [options] [pattern] [path] ...

    options:
        -h --help: this help info.
        -e --exp pattern: the pattern, as an option.
        -f --file: file mode, default :nil.
        -w --words: whole words mode, default :nil. A name may have
            a ! or a ? in it, so neither ends a word.
        -x --regexp: regexp mode, default :nil.
        -c --coded: encoded pattern mode, default :nil.
        -m --md: md doc mode, default :nil.
        -j --jobs num: max files per batch, default 0, as suits.
        -v --inverse: invert match, select non-matching lines, default :nil.
        -i --ignore-case: case-insensitive mode, default :nil.
        -n --line-number: prefix line numbers, default :nil.
        -k --count: how many lines match, of each file with -f or
            several paths, not the lines, default :nil.
        -C --context num: num lines before and after each match,
            -- between groups apart, with -n a match's number
            followed by : and the others' by -, default 0.
        -o --only: only the text that matches, each match a line,
            default :nil.

    pattern, with -x, or with -w; else it is the text itself:
        ^  start of line
        $  end of line
        !  start/end of a ChrysaLisp word, my-name is one
        \\b start/end of a word of \\w, my-name is two
        \\B not one
        .  any char
        +  one or more
        *  zero or more
        ?  zero or one
        +? lazy one or more
        *? lazy zero or more
        ?? lazy zero or one
        |  or
        [] class, [0-9], [abc123], [^ \\t], [\\w.-]
        () group
        \\r return
        \\f form feed
        \\v vertical tab
        \\n line feed
        \\q double quote
        \\t tab
        \\s [ \\r\\f\\v\\n\\t]
        \\S [^ \\r\\f\\v\\n\\t]
        \\d [0-9]
        \\D [^0-9]
        \\l [a-z]
        \\u [A-Z]
        \\a [A-Za-z]
        \\p [A-Za-z0-9]
        \\w [A-Za-z0-9_]
        \\W [^A-Za-z0-9_]
        \\x [A-Fa-f0-9]
        \\\\ esc for \\ etc

    A pattern with spaces, ! or | in it is quoted, \q!word!\q, as
    the command line splits at each of them.

    If no paths given on command line
    then will grep from stdin.")
(("-e" "--exp") ,(opt-str 'pattern))
(("-f" "--file") ,(opt-flag 'opt_f))
(("-w" "--words") ,(opt-flag 'opt_w))
(("-x" "--regexp") ,(opt-flag 'opt_x))
(("-c" "--coded") ,(opt-flag 'opt_c))
(("-m" "--md") ,(opt-flag 'opt_m))
(("-j" "--jobs") ,(opt-num 'opt_j))
(("-v" "--inverse") ,(opt-flag 'opt_v))
(("-i" "--ignore-case") ,(opt-flag 'opt_i))
(("-n" "--line-number") ,(opt-flag 'opt_n))
(("-k" "--count") ,(opt-flag 'opt_k))
(("-C" "--context") ,(opt-num 'opt_C))
(("-o" "--only") ,(opt-flag 'opt_o))
))

;a line to show: none in a code block if -m, a ``` line opening or
;closing one, state the fence, :t inside one; its match turned about
;if -v
(defun grep-line? (line)
	(cond
		((and opt_m (starts-with "```" line)) (setq state (not state)) :nil)
		((and opt_m state) :nil)
		(:t (defq hit (match? (if opt_i (to-lower line) line) meta))
			(if opt_v (not hit) hit))))

;a line to stdout, its number first if -n, : after it if a match, - if
;of the context
(defun grep-print (at line mark)
	(print (if opt_n (str at mark) "") line))

;the lines of a match: the line, or with -o each text of it that matches
(defun grep-hit (at line)
	(if (and opt_o (not opt_v))
		(each (lambda (match)
				(bind '((i j) &ignore) match)
				(grep-print at (slice line i j) ":"))
			(matches (if opt_i (to-lower line) line) meta))
		(grep-print at line ":")))

;grep a stream to stdout, how many lines match if -k, the name of what it
;is first if given
(defun grep-stream (stream &optional name)
	(when stream
		(defq state :nil count 0 before (list) after 0 shown 0)
		(lines! (lambda (line)
				(task-slice)
				(defq at (inc (!)))
				(cond
					((grep-line? line)
						(setq count (inc count))
						(unless opt_k
							(when (> opt_C 0)
								;-- if apart from the last printed, then the lines
								;kept before it
								(and (> shown 0) (> (- at (length before)) (inc shown)) (print "--"))
								(each (lambda ((n l)) (grep-print n l "-")) before)
								(clear before))
							(grep-hit at line)
							(setq after opt_C shown at)))
					((> after 0)
						(setq after (dec after) shown at)
						(unless opt_k (grep-print at line "-")))
					((> opt_C 0)
						(push before (list at line))
						(if (> (length before) opt_C) (setq before (slice before 1 -1)))))
				:nil)
			stream)
		(if opt_k (print (if name (str name ":") "") count))))

;call (hit at line) for each line of a file that matches, till it gives
;other than :nil, at its number if -n: a block of whole lines at a time
;searched as one text
;so much searched and the pattern is worth native code of its own, that takes
;some 4ms to make the first time a machine meets it and under 1ms after
(defq +grep_own 0x100000 searched 0)

(defun grep-own (size)
	;one looked for by a text it holds is not run enough to gain
	(when (and searched (> (setq searched (+ searched size)) +grep_own))
		(setq searched :nil)
		(when (and meta (< (length (last meta)) 2))
			(import "lib/text/regexp_make.inc")
			(regexp-native meta))))

(defun grep-blocks (stream hit)
	(defq at 1 done :nil)
	(while (and (not done) (defq text (read-lines stream +grep_block)))
		;the lines before a place counted, from the last place asked for
		(defq seen 0 count-to (# (if opt_n
				(setq at (+ at (length (substr (slice text seen %0) "\n"))) seen %0))))
		(setq done (some (lambda ((start end))
				(task-slice)
				(count-to start)
				(hit at (slice text start end)))
			(partition (lines-matching (if opt_i (to-lower text) text) meta) 2)))
		(count-to (length text))
		(++ at)
		(grep-own (length text))
		(task-slice))
	done)

;-m, -v and -C go by what the lines round one are, so look at every line
(defun grep-by-line? () (or opt_m opt_v (> opt_C 0)))

;the file's name to stdout if a line of it is one to show, with -k and
;how many lines are, if any are
(defun grep-file (file)
	(with-read-lock file
		(when (defq state :nil count 0 stream (file-stream file))
			(defq found (lambda (& &)
					(setq count (inc count))
					(unless opt_k (print file) :t)))
			(if (grep-by-line?)
				(lines! (lambda (line)
						(task-slice)
						(if (grep-line? line) (found 0 line)))
					stream)
				(grep-blocks stream found))
			(and opt_k (> count 0) (print file ":" count))
			(setq stream :nil))))

(defun grep-path (file &optional name)
	(with-read-lock file
		(when (defq stream (file-stream file))
			(cond
				((grep-by-line?) (grep-stream stream name))
				(:t (defq count 0)
					(grep-blocks stream (lambda (at line)
						(setq count (inc count))
						(unless opt_k (grep-hit at line))
						:nil))
					(if opt_k (print (if name (str name ":") "") count))))
			(setq stream :nil))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq pattern "" opt_f :nil opt_w :nil
				opt_x :nil opt_c :nil opt_m :nil
				opt_v :nil opt_i :nil opt_n :nil opt_k :nil opt_C 0 opt_o :nil
				opt_j 0 args (options stdio usage)))
		(and (eql pattern "") (> (length args) 1)
			(defq pattern (second args) args (erase args 1 2)))
		(if opt_c (setq pattern (hex-decode pattern)))
		(when (bind '(meta &ignore) (query pattern opt_w opt_x opt_i :t))
			(cond
				(opt_f
					(defq jobs (options-files args))
					(farm-files (cat (first args) " -c -f -e " (hex-encode pattern)
							(if opt_w " -w" "") (if opt_x " -x" "")
							(if opt_m " -m" "") (if opt_v " -v" "")
							(if opt_i " -i" "") (if opt_n " -n" "")
							(if opt_k " -k" ""))
						jobs opt_j (# (each (const grep-file) %0))))
				(:t (if (empty? (defq jobs (rest args)))
						;grep stream from stdin
						(grep-stream (io-stream 'stdin))
						;grep stream from args, each named if -k of several
						(each (lambda (job) (grep-path job (and opt_k (> (length jobs) 1) job))) jobs)))))))
