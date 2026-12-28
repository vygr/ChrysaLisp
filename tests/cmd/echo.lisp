(report-header "echo: its args, a space between them")
(import "lib/task/pipe.inc")

(defun eo-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(test-cases
	(eo-out "echo one two") "one two\n"
	;the spaces between args are not of them, those in a quoted one are
	(eo-out "echo   one    two  ") "one two\n"
	(eo-out "echo \qone  two\q three") "one  two three\n"
	(eo-out "echo \qa | b ! c\q") "a | b ! c\n"
	;with none, an empty line
	(eo-out "echo") "\n")
(assert-true "an option it has not is its help" (starts-with "Usage: echo " (eo-out "echo -z one")))
