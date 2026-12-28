(report-header "Repl: a stream's forms run in turn, its name and line, and an error")

(defun re-run (text)
	(repl (string-stream text) "re_name"))

(test-cases
	(re-run "1 2 (+ 1 2)") 3
	(re-run "") :nil
	(re-run ";nothing") :nil
	(re-run "(repl-info)") '("re_name" 1))

;each form is expanded, and bound, after the one before it has run
(assert-eq "a macro of one form is there for the next" 7 (re-run "(defmacro re-seven () 7) (re-seven)"))
(assert-eq "what it defines is where it is run" 9 (progn (repl (string-stream "(defq re_made 9)") "re_name") re_made))

;the first error ends it, and is its value
(defq re_count 0)
(assert-error "an error" (re-run "(++ re_count) (throw {re stop} 1) (++ re_count)") {re stop})
(assert-eq "and what was after it is not run" 1 re_count)
(assert-list-eq "it says the name and the line it was at" '("re_name" 3)
	(catch (re-run "1\n2\n(throw {re line} 1)") (list %5 %6)))
(assert-error "a form that can not be read" (re-run "(++ re_count) (") "missing ) wrong_types")
(assert-eq "after those that can" 2 re_count)

;one in another, and after an error, the name is as it was
(defq re_before (first (repl-info)))
(assert-list-eq "a repl in a repl, and back" '(("re_in" 1) ("re_name" 2))
	(re-run "\n(list (repl (string-stream {(repl-info)}) {re_in}) (repl-info))"))
(catch (re-run "(throw {re} 1)") :t)
(assert-eq "the name again after them all" re_before (first (repl-info)))

(assert-error "no name" (repl (string-stream "")) {(repl stream path) wrong_num_of_args})
(assert-error "no stream" (repl "1" "re_name") {(repl stream path) not_a_stream})
(assert-error "a name that is no str" (repl (string-stream "") 1) {(repl stream path) not_a_string})
