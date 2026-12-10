(import "lib/options/options.inc")
(import "lib/task/cmd.inc")
(import "service/lock/app.inc")

(defq usage `(
(("-h" "--help")
"Usage: grep [options] [pattern] [path] ...

    options:
        -h --help: this help info.
        -e --exp pattern: the pattern, as an option.
        -f --file: file mode, default :nil.
        -w --words: whole words mode, default :nil.
        -x --regexp: regexp mode, default :nil.
        -c --coded: encoded pattern mode, default :nil.
        -m --md: md doc mode, default :nil.
        -j --jobs num: max jobs per batch, default 1.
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
        !  start/end of word
        .  any char
        +  one or more
        *  zero or more
        ?  zero or one
        +? lazy one or more
        *? lazy zero or more
        ?? lazy zero or one
        |  or
        [] class, [0-9], [abc123]
        () group
        \\r return
        \\f form feed
        \\v vertical tab
        \\n line feed
        \\q double quote
        \\t tab
        \\s [ \\t]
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
		(:t (defq hit (. search :match? (if opt_i (to-lower line) line) meta))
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
			(. search :search (if opt_i (to-lower line) line) meta))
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

;the file's name to stdout if a line of it is one to show, with -k and
;how many lines are, if any are
(defun grep-file (file)
	(with-read-lock file
		(when (defq state :nil count 0 stream (file-stream file))
			(lines! (lambda (line)
					(task-slice)
					(when (grep-line? line)
						(setq count (inc count))
						(unless opt_k (print file) :t)))
				stream)
			(and opt_k (> count 0) (print file ":" count))
			(setq stream :nil))))

(defun grep-path (file &optional name)
	(with-read-lock file
		(when (defq stream (file-stream file))
			(grep-stream stream name)
			(setq stream :nil))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq pattern "" opt_f :nil opt_w :nil
				opt_x :nil opt_c :nil opt_m :nil
				opt_v :nil opt_i :nil opt_n :nil opt_k :nil opt_C 0 opt_o :nil
				opt_j 1 args (options stdio usage)))
		(and (eql pattern "") (> (length args) 1)
			(defq pattern (second args) args (erase args 1 2)))
		(if opt_c (setq pattern (hex-decode pattern)))
		(when (bind '(search meta &ignore) (query pattern opt_w opt_x opt_i))
			(cond
				(opt_f
					;from args ?
					(if (empty? (defq jobs (rest args)))
						;no, so from stdin
						(lines! (# (push jobs %0) :nil) (io-stream 'stdin)))
					(if (<= (length jobs) opt_j)
						;do the work when batch size ok !
						(each (const grep-file) jobs)
						;do them all out there, by calling myself !
						(each (lambda ((job result)) (prin result))
							(pipe-farm (map (# (str (first args) " -c -f -e " (hex-encode pattern)
											(if opt_w " -w" "") (if opt_x " -x" "")
											(if opt_m " -m" "") (if opt_v " -v" "")
											(if opt_i " -i" "") (if opt_n " -n" "")
											(if opt_k " -k" "")
											" -j " opt_j
											" " (slice (str %0) 1 -2)))
									(partition jobs opt_j))))))
				(:t (if (empty? (defq jobs (rest args)))
						;grep stream from stdin
						(grep-stream (io-stream 'stdin))
						;grep stream from args, each named if -k of several
						(each (lambda (job) (grep-path job (and opt_k (> (length jobs) 1) job))) jobs)))))))
