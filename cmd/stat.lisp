(import "lib/task/options.inc")
(import "lib/date/date.inc")

(defq usage `(
(("-h" "--help")
"Usage: stat [options] [path] ...

    options:
        -h --help: this help info.
        -s --size: its size, in bytes.
        -d --date: when it was written.
        -a --age: how long ago that was.
        -m --mode: who may read, write and run it.
        -b --biggest: the biggest first.
        -n --newest: the newest first.
        -t --total: a last line, how many files
            and how many bytes they are in all.

    If none of -s -d -a -m is given, all but the
    age.

    If no paths given on command line
    then paths are read from stdin.

    eg.
    files obj/ boot_image | stat -s -t
    files lib/ .inc | stat -a -n | head")
(("-s" "--size") ,(opt-flag 'opt_s))
(("-d" "--date") ,(opt-flag 'opt_d))
(("-a" "--age") ,(opt-flag 'opt_a))
(("-m" "--mode") ,(opt-flag 'opt_m))
(("-b" "--biggest") ,(opt-flag 'opt_b))
(("-n" "--newest") ,(opt-flag 'opt_n))
(("-t" "--total") ,(opt-flag 'opt_t))
))

(defun stat-date (secs)
	; (stat-date secs) -> str
	;so that they are in order as text too
	(bind '(s m h dy mo yr &ignore) (date secs))
	(apply (const cat) (map (# (cat %1 (pad (str %0) %2 "0")))
		(list yr (inc mo) dy h m s) '("" "-" "-" " " ":" ":") '(4 2 2 2 2 2))))

(defun stat-age (secs)
	; (stat-age secs) -> str
	;the two biggest of its days, hours, minutes and seconds
	(defq left (max 0 secs) parts (reduce (lambda (out (size name))
			(if (or (nempty? out) (>= left size)) (push out (cat (str (/ left size)) name)))
			(setq left (% left size))
			out)
		'((86400 "d") (3600 "h") (60 "m") (1 "s")) (list)))
	(if (empty? parts) "0s" (join (slice parts 0 (min 2 (length parts))) " ")))

(defun stat-mode (mode)
	; (stat-mode mode) -> str
	;as rwxr-xr-x, its owner, its group and the rest, a d before that of a folder
	(cat (if (= (logand mode +file_mode_kind) +file_mode_folder) "d" "-")
		(apply (const cat) (map! (# (if (bits? mode (>> 0o400 (!))) (slice "rwx" (% (!) 3) (inc (% (!) 3))) "-")) '() 0 9))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_s :nil opt_d :nil opt_a :nil opt_m :nil opt_b :nil opt_n :nil opt_t :nil
				args (options stdio usage)))
		(if (nor opt_s opt_d opt_a opt_m) (setq opt_s :t opt_d :t opt_m :t))
		(defq now (/ (pii-time) +second) found (list))
		(each (lambda (file)
				(task-slice)
				(cond
					((defq info (pii-fstat file))
						(bind '(mtime fsize mode) info)
						(push found (list file mtime fsize mode)))
					((print file ", not there"))))
			(options-files args))
		(if opt_n (sort found (# (- (second %1) (second %0)))))
		(if opt_b (sort found (# (- (third %1) (third %0)))))
		(each (lambda ((file mtime fsize mode))
				(task-slice)
				(print (join (cat (list file) (if opt_s (list (str fsize)) '()) (if opt_d (list (stat-date mtime)) '())
					(if opt_a (list (stat-age (- now mtime))) '()) (if opt_m (list (stat-mode mode)) '())) ", ")))
			found)
		(if opt_t (print "total, " (length found) (if (= (length found) 1) " file, " " files, ")
			(reduce (# (+ %0 (third %1))) found 0) " bytes"))))
