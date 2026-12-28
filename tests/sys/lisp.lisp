(report-header "Sys: this machine, modes, names said, pipes that did not start, and notes")
(import "sys/lisp.inc")

;the host's words are three symbols
(assert-eq "the cpu, abi and os are the first words of the host's" (join (slice (split (pii-host) " ") 0 3) " ")
	(join (list (cpu) (abi) (os)) " "))
(assert-list-eq "each a symbol" '(:t :t :t) (map (# (if (sym? %0) :t)) (list (cpu) (abi) (os))))

;the kind is a number of its bits, not a bit: a socket's has a folder's in it
(assert-list-eq "a mode of a folder, of a file, and a folder's with who may" '(:t :nil :t)
	(map (const folder-mode?) (list +file_mode_folder 0x81a4 (logior +file_mode_folder 0x1ed))))
(assert-list-eq "as the host says of what is here" '(:t :nil)
	(map (# (folder-mode? (elem-get (pii-fstat %0) +fstat_mode))) '("tests" "tests/sys/lisp.lisp")))

;of more than one of a name, the lowest is the same whichever is asked
(defq sl_name (cat "SlLow" (hex-encode (slice (task-mbox) 0 8))) sl_mboxes (list (mail-mbox) (mail-mbox) (mail-mbox))
	sl_said (map (# (mail-declare %0 sl_name "")) sl_mboxes)
	sl_low (hex-encode (reduce (# (if (< (cmp %1 %0) 0) %1 %0)) sl_mboxes)))
(assert-eq "the lowest of three" sl_low (hex-encode (mail-lowest sl_name)))
(assert-true "the first is one of them" (find (hex-encode (mail-first sl_name)) (map (const hex-encode) sl_mboxes)))
(setq sl_said :nil)
(assert-list-eq "and none of none" '(:nil :nil) (list (mail-lowest sl_name) (mail-first sl_name)))
(assert-eq "a node that is not there has no desktop" :nil (desktop? (str-alloc +node_id_size)))

;a pipe has an id for each of its tasks, 0 for one that did not start
(assert-list-eq "neither of two started" '(:nil :nil) (map (const task-started?) (open-pipe '("sys/no/such/a" "sys/no/such/b"))))
(assert-list-eq "a pipe of none" '() (open-pipe '()))
(assert-list-eq "task-mboxes, the first the task's" (list 3 (hex-encode (task-mbox)))
	(progn (defq sl_select (task-mboxes 3)) (list (length sl_select) (hex-encode (first sl_select)))))

;the note a node leaves of what it started
(assert-eq "it is named for the process" "/tmp/chrysalisp_123.session" (node-note 123))
(defq sl_file (cat "tests/scratch/" sl_name ".txt"))
(save "net 5 :ring 3\npid 12\n\nalone\nlink abc-def\n" sl_file)
(assert-list-eq "a line each of a kind and more, others passed over" '(("net" "5" ":ring" "3") ("pid" "12") ("link" "abc-def"))
	(node-note-lines sl_file))
(pii-remove sl_file)
(assert-list-eq "of no file" '() (node-note-lines sl_file))
(assert-true "code kept, a line to say, or nothing" (or (empty? (kept-code-note)) (ends-with "\n" (kept-code-note))))
