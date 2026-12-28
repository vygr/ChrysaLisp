(report-header "File streams: opened to write, to append, to read, and read and written by turns")

(defq fc_path (cat "tests/scratch/fc_" (hex-encode (task-mbox)) ".txt"))
(defun fc-put (mode &rest texts)
	; (fc-put mode text ...) -> what the file then has
	(defq s (file-stream fc_path mode))
	(each (# (write-blk s %0)) texts)
	(setq s :nil)
	(load fc_path))

(assert-eq "one that is not there, to read" :nil (file-stream fc_path))
(assert-eq "to append, made" "one" (fc-put +file_open_append "one"))
(assert-eq "one that is there, added to" "one two three" (fc-put +file_open_append " two" " three"))
(assert-eq "to write, what it had is gone" "four" (fc-put +file_open_write "fo" "ur"))
;a write of a buffer or more goes to the host as one
(defq fc_big (apply (const cat) (map! (# (str (!))) '() 0 3000)))
(assert-true "more than a buffer added" (eql (cat "four" "-" fc_big "+") (fc-put +file_open_append "-" fc_big "+")))
(assert-eq "nothing written" "" (progn (fc-put +file_open_write) (ifn (load fc_path) "")))

;read to where it is and written on from there, and read on after that
(save "0123456789" fc_path)
(defq fc_s (file-stream fc_path +file_open_append))
(write-blk fc_s "ab")
(assert-eq "where it is after a write to its end" 12 (stream-seek fc_s 0 +from_here))
(setq fc_s :nil)
(defq fc_s (file-stream fc_path +file_open_write))
(write-blk fc_s "0123456789")
(stream-seek fc_s 2 +from_start)
(write-blk fc_s "ab")
(assert-eq "written over in the middle, then read on" "456" (progn (stream-flush fc_s) (stream-seek fc_s 0 +from_here) (read-blk fc_s 3)))
(assert-eq "a seek back of what was read" 5 (stream-seek fc_s -2 +from_here))
(setq fc_s :nil)
(assert-eq "the rest is as it was" "01ab456789" (load fc_path))
(pii-remove fc_path)

(assert-error "a path that is no str" (file-stream 5) {(file-stream path [mode]) wrong_types})
(assert-error "a mode that is no num" (file-stream fc_path "w") {(file-stream path [mode]) wrong_types})
(assert-error "none at all" (file-stream) {(file-stream path [mode]) wrong_types})
