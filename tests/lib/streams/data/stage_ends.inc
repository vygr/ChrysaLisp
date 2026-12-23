;the two ends of a pipeline of stages, for tests/lib/streams/stages.lisp
(defun se-source (in out text)
	(write-blk out (cat (if in "in " "") text))
	(stream-flush out))

(defun se-sink (in out mbox)
	(defq said (string-stream (cat "")))
	(while (defq c (read-char in)) (write-char said c))
	(mail-send mbox (cat (str said) (if out " out" ""))))
