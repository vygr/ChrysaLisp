(report-header "Stdio: a command's three streams and its line")
(import "class/stdio/lisp.inc")

;one is made of what a task is told as it starts, so it is a command that says
(assert-eq "its streams by name, one in, two out" "((:stream :in) (:stream :out) (:stream :out))\n"
	(test-output "(print (map (# (type-of (io-stream %0))) '(stdin stdout stderr)))"))
(assert-eq "and none of another name" ":nil\n" (test-output "(print (io-stream 'stdlog))"))
(assert-error "a stdio takes nothing" (create-stdio 1) {(create-stdio) wrong_types})
(assert-error "a stream by a num" (io-stream 5) {(io-stream io) wrong_types})
(assert-error "by nothing" (io-stream) {(io-stream io) wrong_types})
