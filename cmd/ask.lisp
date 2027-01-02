(import "lib/task/options.inc")
(import "lib/agent/agent.inc")

(defq usage `(
(("-h" "--help")
"Usage: ask [options] [word] ...

    options:
        -h --help: this help info.
        -u --url address: the model's server, default the one
            set in the Agent's window, and at first
            http://127.0.0.1:8000/v1
        -m --model name: which of its models, default the one
            set there, or the first it has.
        -c --carry: carry on with the last there was, not a
            new one.
        -l --list: the sessions there are, the last spoken in
            first.
        -v --verbose: what it thinks, and what the commands
            it runs print, as well.

    Ask a language model of this machine something, of
    the system or of anything else. It may look at the
    files of the system to find out, and the commands it
    runs to do so are shown. A change to a file it asks
    for is shown as diff has it, and is made only if you
    say y.

    eg.
    ask how do I make a button light up")
(("-u" "--url") ,(opt-str 'opt_u))
(("-m" "--model") ,(opt-str 'opt_m))
(("-c" "--carry") ,(opt-flag 'opt_c))
(("-l" "--list") ,(opt-flag 'opt_l))
(("-v" "--verbose") ,(opt-flag 'opt_v))
))

(defun ask-change (text)
	; (ask-change str) -> :yes | :no
	;a change shown, and made if the line that is typed next begins with a y
	(prin "\n" text "\nmake this change, y or n ? ")
	(stream-flush (io-stream 'stdout))
	(setq last_kind :nil)
	(if (starts-with "y" (to-lower (trim (ifn (read-line (io-stream 'stdin)) "n")))) :yes :no))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_u :nil opt_m :nil opt_c :nil opt_l :nil opt_v :nil args (options stdio usage)))
		(defq last_kind :nil
			told (lambda (kind text)
				(when (and (nql kind :wait) (or opt_v (find kind '(:text :command))))
					(and last_kind (or (nql kind last_kind) (eql kind :command)) (prin "\n"))
					(prin (if (eql kind :command) (cat "> " text) text))
					(stream-flush (io-stream 'stdout))
					(setq last_kind kind))
				(task-slice)
				(if (eql kind :change) (ask-change text))))
		(cond
			(opt_l (each (lambda ((id title &ignore)) (print title)) (model-sessions)))
			((empty? (rest args)) (print "ask: nothing asked, -h for help"))
			(:t ;as the user has it set, unless it is said here, and a key is for the server it is of
				(bind '(url model key &ignore) (model-settings))
				(defq why (. (Agent (ifn opt_u url) (ifn opt_m (if opt_u :nil model)) told (if opt_c "last") (if opt_u :nil key)) :say (join (rest args) " ")))
				(print)
				(if why (print "ask: " why))))))
