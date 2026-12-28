(report-header "Stdio: a command's output, sent as it goes")

(assert-eq "what it wrote and did not flush is had when it ends" "no line end"
	(test-output "(write-blk (io-stream 'stdout) {no line end})"))
(assert-eq "what it flushed comes before what it did not" "one\ntwo"
	(test-output "(write-line (io-stream 'stdout) {one}) (stream-flush (io-stream 'stdout)) (write-blk (io-stream 'stdout) {two})"))
(assert-eq "one that says nothing" "" (test-output "(+ 1 2)"))
