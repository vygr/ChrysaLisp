(import "lib/options/options.inc")
(import "service/lock/app.inc")

(defq usage `(
(("-h" "--help")
"Usage: head [options file]

    options:
        -h --help: this help info.
        -c --count num: line count, default 10.

    Returns lines from start of file or stdin.

    Defaults to first 10 lines.")
(("-c" "--count") ,(opt-num 'opt_c))
))

(defun main ()
	;initialize pipe details and command args, abort on error
	(and
		(defq stdio (create-stdio))
		(defq opt_c 10 args (options stdio usage))
		(if (<= (length args) 1)
			(lines! print (io-stream 'stdin) 0 opt_c)
			;the path named first: a form given as the key is read as (key
			;timeout)
			(defq file (second args))
			(with-read-lock file
				(when (defq stream (file-stream file))
					(lines! print stream 0 opt_c)
					(setq stream :nil))))))
