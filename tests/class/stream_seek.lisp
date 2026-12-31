(report-header "Streams: Seek Operations")

(defun ss-chars (s)
	; (ss-chars stream) -> str
	;a char at the start of the alphabet, at 5, 2 on, 3 back and 2 from the end
	(cat (char (read-char s)) (apply (const cat) (map (lambda ((offset whence))
			(stream-seek s offset whence)
			(char (read-char s)))
		(list (list 5 +from_start) (list 2 +from_here) (list -3 +from_here) (list -2 +from_end))))))

(defq ss_all "abcdefghijklmnopqrstuvwxyz" ss_ms (memory-stream) ss_file "tests/scratch/tmp_seek_test.txt")
(assert-eq "a string stream" "afigy" (ss-chars (string-stream ss_all)))
(write-blk ss_ms ss_all)
(stream-seek ss_ms 0 +from_start)
(assert-eq "a memory stream" "afigy" (ss-chars ss_ms))
(save ss_all ss_file)
(assert-eq "a file stream" "afigy" (ss-chars (file-stream ss_file)))
(pii-remove ss_file)

;a file stream flushed, and flushed again with nothing written between.
;The second had no buffer to send, and worked out a length less than
;nothing for the host to write, class/fstream/class.vp. A host is free to
;do what it likes with that, found on a host that did not ignore it
(defq fl_file "tests/scratch/flush_twice.txt" fl_stream (file-stream fl_file +file_open_write))
(write-blk fl_stream "one ")
(stream-flush fl_stream)
(stream-flush fl_stream)
(stream-flush fl_stream)
(write-blk fl_stream "two")
(stream-flush fl_stream)
(setq fl_stream :nil)
(assert-eq "flushed more than once, a file is what was written to it" "one two" (load fl_file))
(defq fl_stream (file-stream fl_file +file_open_write))
(stream-flush fl_stream)
(setq fl_stream :nil)
(assert-eq "and one flushed with nothing ever written is empty" 0 (length (ifn (load fl_file) "")))
(pii-remove fl_file)

;a read or write of more than a file stream's buffer goes to the host past
;the buffer, class/fstream/class.vp :read_direct and :write_direct. What
;the buffer holds goes first, and small reads and writes after are as they were
(defq dr_file "tests/scratch/tmp_direct_test.bin"
	dr_big (apply (const cat) (map! (# (char (logand (* (!) 7) 255))) '() 0 20000))
	dr_mid (apply (const cat) (map! (# (char (logand (* (!) 13) 255))) '() 0 9000))
	dr_all (cat "small" dr_big "tiny" dr_mid "end")
	dr_stream (file-stream dr_file +file_open_write))
(each (# (write-blk dr_stream %0)) (list "small" dr_big "tiny" dr_mid "end"))
(setq dr_stream :nil)
(assert-eq "small, big, small, big and small writes, a file of them in order" dr_all (load dr_file))
(defq dr_stream (file-stream dr_file))
(read-blk dr_stream 3)
(assert-eq "a big read, what was in the buffer first" (slice dr_all 3 15003) (read-blk dr_stream 15000))
(read-blk dr_stream 7)
(assert-eq "a big read past the end is what there is" (slice dr_all 15010 -1) (read-blk dr_stream 50000))
(assert-eq "and then the end" :nil (read-blk dr_stream 50000))
(stream-seek dr_stream 100 +from_start)
(assert-eq "a big read after a seek" (slice dr_all 100 10100) (read-blk dr_stream 10000))
(stream-seek dr_stream -5 +from_here)
(assert-eq "a relative seek after a big read" (slice dr_all 10095 10105) (read-blk dr_stream 10))
(setq dr_stream :nil)
(pii-remove dr_file)
