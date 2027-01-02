(report-header "A command line run while its task may be told to stop")

(import "lib/agent/run.inc")

(defq ru_asked 0)
;it says nothing for several ticks, and then something
(assert-list-eq "a slow one is waited for, and what it says is all there is" '(("done\n") :t)
	(list (line-run "lisp -r (task-sleep 350000) (print {done})" "" (lambda () (++ ru_asked) :nil) (const (* 20 +second))) (> ru_asked 1)))
(assert-list-eq "it stops when told" '("" "stopped") (line-run "lisp -r (task-sleep 3000000) (print {done})" "" (lambda () :stop) (const (* 20 +second))))
(assert-list-eq "and when its time is gone" '("" "it took too long, it was stopped") (line-run "lisp -r (task-sleep 3000000) (print {done})" "" (lambda () :nil) 1))
;how long it takes is not what is asked: 20 seconds was too few for a Pi 4 with all its nodes busy
(assert-list-eq "it reads what it is given, more of it than a stream sends with no answer" '(200000 :nil)
	(progn (bind '(ru_out &optional ru_why) (line-run "sort" (pad "" 200000 "abcdefghi\n") (lambda () :nil) (const (* 600 +second))))
		(list (length ru_out) ru_why)))
