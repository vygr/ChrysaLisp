(report-header "Streams: EOF behaviour")

(defq eof_reads (list (list "read-char" read-char) (list "read-blk" (# (read-blk %0 10))) (list "read-line" read-line)
	(list "read-ubyte" (# (read-ubyte %0))) (list "read-ushort" (# (read-ushort %0))) (list "read-uint" (# (read-uint %0)))
	(list "read-byte" (# (read-byte %0))) (list "read-short" (# (read-short %0))) (list "read-int" (# (read-int %0))) (list "read-long" (# (read-long %0)))
	;read-bits gives -1 at an end, and read-avail a str of none
	(list "read-bits" (# (nql -1 (read-bits %0 (nums 0 0) 8)))) (list "read-avail" (# (nql "" (read-avail %0))))))
(defun eof-wrong (ms)
	; (eof-wrong ms) -> (name ...)
	;the reads that gave other than the end
	(map (const first) (filter (lambda ((name fnc)) (fnc ms)) eof_reads)))

(assert-list-eq "every read of an empty stream" '() (eof-wrong (memory-stream)))
(defq ms (memory-stream))
(write-line ms "hello")
(stream-seek ms 0 +from_start)
(read-line ms)
(assert-list-eq "every read of one that is read to its end" '() (eof-wrong ms))
