;assures lib/task/cmd
(report-header "Pipe: Stdin Mailbox, Close & Abort")
(import "lib/task/pipe.inc")

(defun pipe-test-child (reply_mbox body)
	; (pipe-test-child reply_mbox body) -> pipe
	;child runs body, then reports to the reply mailbox when it gets past it
	(Pipe (cat "lisp -r " body
			" (mail-send (hex-decode {" (hex-encode reply_mbox) "}) {done})")))

; --- Command stdin has its own mailbox, leaving the task mailbox free ---
(defq pipe_out (list))
(pipe-run "lisp -r (print (if (eql (in-mbox (io-stream 'stdin)) (task-mbox)) {shared} {free}))"
	(# (push pipe_out %0)))
(assert-true "stdin not task mailbox" (found? (apply (const cat) pipe_out) "free"))

; --- Close, the stdin EOF path, of a command blocked on stdin ---
(defq reply_mbox (mail-mbox)
	pipe (pipe-test-child reply_mbox "(read-line (io-stream 'stdin))"))
;nothing yet is checked for a while, the done is waited for: a busy machine
;is not a failure, a hang is the runner's to report
(assert-eq "pipe close blocked" :nil (mail-read-timeout reply_mbox 100000))
(. pipe :close)
(assert-eq "pipe close stdin" "done" (mail-read reply_mbox))

; --- Eof, the end of stdin with the pipe left open, what the command
; --- says after it is still read, and a write after it is dropped ---
(defq pipe (Pipe "lisp -r (read-line (io-stream 'stdin)) (print {after eof})")
	pipe_out (list))
(. pipe :eof)
(. pipe :write "dropped")
(while (defq data (. pipe :read))
	(unless (eql data :t) (push pipe_out data)))
(. pipe :close)
(assert-true "pipe eof, then its output" (found? (apply (const cat) pipe_out) "after eof"))

; --- pipe-run gives a command nothing: lisp with a file, which reads its
; --- stdin after the file, goes on to its end ---
(defq pipe_file (cat "tests/scratch/tmp_pipe_run_" (str (pii-pid)) ".lisp") pipe_out (list))
(save "(print {the file was run})" pipe_file)
(pipe-run (cat "lisp " pipe_file) (# (push pipe_out %0)))
(pii-remove pipe_file)
(assert-true "pipe-run of lisp with a file ends, its stdin ended for it"
	(found? (apply (const cat) pipe_out) "the file was run"))

; --- Abort, the signal path ---
(defq reply_mbox (mail-mbox)
	pipe (pipe-test-child reply_mbox "(mail-read (task-mbox))"))
(assert-eq "pipe abort blocked" :nil (mail-read-timeout reply_mbox 100000))
(. pipe :abort)
(assert-eq "pipe abort mailbox" "done" (mail-read reply_mbox))
(defq reply_mbox (mail-mbox)
	pipe (pipe-test-child reply_mbox "(read-line (io-stream 'stdin))"))
(assert-eq "pipe abort stdin blocked" :nil (mail-read-timeout reply_mbox 100000))
(. pipe :abort)
(assert-eq "pipe abort stdin" "done" (mail-read reply_mbox))
;reader errors, an unbalanced form must be reported and must not crash
;the node
(each (lambda ((name cmdline err))
		(defq pipe_out (list))
		(pipe-run cmdline (# (push pipe_out %0)))
		(assert-true name (found? (apply (const cat) pipe_out) err)))
	'(("read missing )" "lisp -r (print (+ 1 2)" "missing )")
		("read unexpected )" "lisp -r (print 1))" "unexpected )")))

; --- Abort of a command that never reads or writes. It is signalled, and
; --- (task-sleep) and (task-slice) are where it finds that it was, an
; --- error there
(defun pipe-told (reply_mbox body)
	; (pipe-told reply_mbox body) -> pipe
	;a command that says it has started, runs body, and says so if it is
	;stopped by an error. It is waited for to start, how long that takes
	;is the machine's affair
	(defq pipe (Pipe (cat "lisp -r (progn (mail-send (hex-decode {" (hex-encode reply_mbox)
				"}) {started}) (catch " body " (progn (mail-send (hex-decode {" (hex-encode reply_mbox)
				"}) (if (found? (str %0) {task_aborted}) {aborted} {other})) :nil)))")))
	(assert-eq "the command starts" "started" (mail-read reply_mbox))
	pipe)
;a task is stopped by an error
(defq reply_mbox (mail-mbox)
	pipe (pipe-told reply_mbox (cat "(task-sleep " (str 600000000) ")")))
(assert-eq "a command that only sleeps says no more" :nil (mail-read-timeout reply_mbox 200000))
;its sleep is longer than the suite waits for a module, so that it is
;told at all is that it was woken
(. pipe :abort)
(assert-eq "aborted, it is woken and stopped, it does not sleep on" "aborted" (mail-read reply_mbox))
(defq reply_mbox (mail-mbox) pipe (pipe-told reply_mbox "(while :t (task-slice))"))
(assert-eq "a command that only works, and lets others run, says no more" :nil (mail-read-timeout reply_mbox 200000))
(. pipe :abort)
(assert-eq "aborted, it is stopped" "aborted" (mail-read reply_mbox))
(defq reply_mbox (mail-mbox) pipe (pipe-told reply_mbox
		(cat "(progn (catch (task-sleep " (str 600000000) ") :t) (while :t (task-sleep 1000)))")))
(task-sleep 200000)
(. pipe :abort)
(assert-eq "one that catches the error and sleeps again is stopped again" "aborted" (mail-read reply_mbox))
;a task that is not aborted sleeps and wakes as it did
(defq t0 (pii-time))
(task-sleep 50000)
(assert-true "a sleep is still a sleep" (>= (- (pii-time) t0) 50000))

; --- A farm of commands, and one of them that never answers in time ---
(import "lib/task/cmd.inc")
(defq farmed (pipe-farm (list "echo one" "echo two" "echo three")))
(assert-list-eq "pipe farm, every command answered" '("one" "three" "two")
	(sort (map (# (first (split (second %0) "\n"))) farmed)))
(assert-eq "pipe farm, nothing to do" 0 (length (pipe-farm (list))))
;the slow one is given out three times, then the farm stops, with the
;result of the quick one and none for the slow. Given again it is given
;twice as long, 1, 2 and 4 s, so the slow one sleeps far longer than all
;three: a busy machine is late to look, and its answer must not come first.
;The farm does not wait for it, it is over at about 7 s
(defq farmed (pipe-farm (list "echo quick"
			(cat "lisp -r (task-sleep " (str 60000000) ")")) 1000000))
(assert-list-eq "pipe farm, a command that is too slow is given up on" '("echo quick")
	(map (const first) farmed))

; --- The files of a command, by its -j: here if one batch, else a farm ---
(defq nodes (length (lisp-nodes :t)) farm_files '("lib/task/pipe.inc" "lib/task/cmd.inc" "lib/task/farm.inc"))
(assert-list-eq "farm parts, of as many as told, in their order" '((1 2) (3 4) (5)) (farm-parts '(1 2 3 4 5) 2))
(assert-list-eq "farm parts, 0 is a batch a node, of as many as the least or more" (list (min nodes (length (files-all "lib/math"))) 1 1)
	(list (length (farm-parts (map (const str) (files-all "lib/math")) 0)) (length (farm-parts farm_files 0 3)) (length (farm-parts farm_files 0 40))))
;dealt out by size, the biggest first, and each file once
(defq farm_all (files-all "lib/task") farm_dealt (farm-parts farm_all 0))
(assert-list-eq "farm parts, every file is in one of them" (sort (cat farm_all)) (sort (apply (const cat) farm_dealt)))
(assert-true "farm parts, the biggest first in each" (or (= nodes 1) (every (lambda (part)
	(defq sizes (map (# (elem-get (pii-fstat %0) +fstat_fsize)) part)) (eql (str sizes) (str (sort (cat sizes) (# (- %1 %0)))))) farm_dealt)))
(defun farm-said (cmd size &optional patience)
	; (farm-said cmd size [patience]) -> (lost here said)
	;how it went, what was done here, and the first word of each line said
	(defq here (list) said (list))
	(list (farm-files cmd farm_files size (# (push here %0))
			(# (each (lambda (line) (push said (first (split line)))) (filter nempty? (split %0 "\n")))) :nil patience) here said))
(assert-eq "farm files, no more than a batch is done here" (str (list 0 (list farm_files) '())) (str (farm-said "hash" 3)))
(assert-eq "farm files, more are farmed, and said in the order of the batches" (str (list 0 '() farm_files)) (str (farm-said "hash" 2)))
;a batch that has no answer is not passed over: its files are counted, and
;said on stderr
(assert-eq "farm files, those that had no answer are counted" (str '(3 () ())) (str (farm-said "lisp -r (task-sleep 20000000) | hash" 2 100000)))

;a pipe that is told its input has ended, read till it stops, and closed,
;closes at once. A stderr can stop, and be read as stopped, while the last
;of the stdout is still coming, and the close then waited for it to stop
;again, which it never would, till the abort timer of 2 seconds went.
;
;A close now waits for every stream to stop, with no timer, so that it
;comes back is what is held to. It was a time, then the abort timer, and a
;Pi with every test running failed each now and then: a time says how busy
;the nodes were, not whether the close was right
(each (lambda (cmdline)
		(defq pc (Pipe cmdline) pc_out (list))
		(. pc :eof)
		(while (defq pc_data (. pc :read)) (if (str? pc_data) (push pc_out pc_data)))
		(assert-eq (cat "closes after eof, " cmdline) pc (. pc :close))
		(assert-true (cat "and all it said was read, " cmdline) (nempty? pc_out)))
	(list "echo one two" "files cmd/ .lisp" "files lib/asm/ .inc | wc" "files cmd/ | head -n 3"))

;an outfun that goes wrong is an error the caller has, and not a task that
;waits for ever on the pipe it let go of
(defq pipe_err :nil)
(assert-error "an outfun of the wrong number of args is an error" (pipe-run "echo one two" (# :nil)) {(bind (param ...) seq) wrong_num_of_args !})
(setq pipe_out (list))
(assert-error "an outfun that throws is an error" (pipe-run "files cmd/ .lisp" (# (throw "mine" %0))) {mine})
(pipe-run "echo one two" (# (push pipe_out %0)))
(assert-true "and a pipe run after it is as ever" (nempty? pipe_out))

;a pipe let go of while open ends its stdin and goes, it is not waited on
;for ever. One that had not been read, one mid way, and one written to.
;
;Gone is when its commands have ended, and not for ever is all that is
;held to: there is no timer in letting go, so no time that would mean a
;fault short of never. It was a second by the clock. On a Pi with every
;test running, 48 of these over 12 runs were 12 to 110ms but for those of
;files | sort, the one with work to finish: 226, 263, 274 and 885ms. And
;so over the second once in some twenty runs, which is what a soak showed
(each (lambda (cmdline)
		(defq pd (Pipe cmdline))
		(if (eql cmdline "cat") (. pd :write "abc"))
		(if (eql cmdline "echo one two") (. pd :read))
		(setq pd :nil)
		(assert-true (cat "a pipe let go of open is gone, " cmdline) (not pd)))
	(list "echo one two" "echo one | cat" "cat" "files cmd/ .lisp | sort"))
(setq pipe_out (list))
(pipe-run "echo one two" (# (push pipe_out %0)))
(assert-true "and a pipe run after them is as ever" (nempty? pipe_out))
;an abort, before and after the end of stdin
(each (lambda (ended)
		(defq pd (Pipe "lisp -r (while :t (task-sleep 100000))"))
		(if ended (. pd :eof))
		(. pd :abort)
		(setq pd :nil)
		(assert-true (cat "a pipe aborted is gone, stdin ended " (str ended)) (not pd)))
	(list :nil :t))

;a command that does not exist is no pipe, and is said to be none at once.
;The kernel starts no task for a .lisp file that is not there, and says so
(assert-eq "a command that does not exist is no pipe" :nil (Pipe "no_such_command_zyz"))
(assert-eq "nor one with it in the middle" :nil (Pipe "echo one | no_such_command_zyz | cat"))
(assert-eq "nor one with it at the end" :nil (Pipe "echo one | no_such_command_zyz"))
(defq pipe_ask (mail-mbox))
(open-task "cmd/no_such_command_zyz.lisp" (task-nodeid) +kn_call_pin 0 pipe_ask)
(defq pipe_said (mail-read pipe_ask))
(assert-eq "the kernel gives no task for a file that is not there" 0
	(get-long (getf pipe_said +kn_msg_reply_id) 0))
;an id of 0 does not say who could not, so the kernel that answers does
(assert-eq "and says it is this node that did not" (hex-encode (task-nodeid))
	(hex-encode (getf pipe_said +kn_msg_reply_node)))
(defq pipe_far (last (lisp-nodes :t)))
(open-task "cmd/no_such_command_zyz.lisp" pipe_far +kn_call_pin 0 pipe_ask)
(setq pipe_said (mail-read pipe_ask))
(assert-eq "another node asked for it gives none, and says it is that node" (hex-encode (cat (char 0 +long_size) pipe_far))
	(hex-encode (cat (slice (getf pipe_said +kn_msg_reply_id) 0 +long_size) (getf pipe_said +kn_msg_reply_node))))
(open-task "(task-sleep 1)" pipe_far +kn_call_pin 0 pipe_ask)
(setq pipe_said (mail-read pipe_ask))
(assert-eq "one that is started says who started it too, the node its id has" (hex-encode (slice (getf pipe_said +kn_msg_reply_id) +long_size -1))
	(hex-encode (getf pipe_said +kn_msg_reply_node)))
;the commands of such a pipeline that did start are told to go, and do
(setq pipe_out (list))
(times 20 (Pipe "cat README.md | no_such_command_zyz | cat"))
(pipe-run "echo one two" (# (push pipe_out %0)))
(assert-true "and a pipe run after them is as ever" (nempty? pipe_out))

;a command whose file is there and throws as it loads. Its task has no
;main, and went with the pipe still waiting to hear it was up. It is
;started as a form that catches the load, takes its stdio and says why
(save "(defq tmp_pipe_load (tmp-pipe-no-such-function 1))\n(defun main ()\n\t(print {never}))\n"
	"cmd/tmp_pipe_bad_load.lisp")
(setq pipe_out (list))
(pipe-run "tmp_pipe_bad_load" (# (push pipe_out %0)))
(defq pipe_said (apply (const cat) (cat (list "") pipe_out)))
(assert-true "and the pipe is told why" (nempty? (substr pipe_said "symbol_not_bound")))
(assert-true "with the name of what was not there" (nempty? (substr pipe_said "tmp-pipe-no-such-function")))
(assert-true "its main is not run" (empty? (substr pipe_said "never")))
(setq pipe_out (list))
(pipe-run "echo one | tmp_pipe_bad_load | cat" (# (push pipe_out %0)))
(assert-true "in the middle of a pipeline it is the same"
	(nempty? (substr (apply (const cat) (cat (list "") pipe_out)) "symbol_not_bound")))
(pii-remove "cmd/tmp_pipe_bad_load.lisp")
(setq pipe_out (list))
(pipe-run "echo one two" (# (push pipe_out %0)))
(assert-true "and a pipe run after it is as ever" (nempty? pipe_out))

(undef (env) 'pipe_ask 'pipe_err 'pipe 'pipe_out 'reply_mbox 'farmed)

;what a command says on its stderr and what it says on its stdout are two
;streams, and come in either order. A pipe that took the stdout stopping
;for the end lost the stderr that came after it, the error a command ended
;with, one time in some dozens on a machine with a lot to do. A command
;says its stderr is stopping too now, and the pipe is closed when all it
;says has stopped. Many times over, to see
(defq pipe_lost 0 pipe_both 0)
(times 60
	(defq pipe_out (list))
	(pipe-run "lisp -r (write-line (io-stream (quote stderr)) {oops, on stderr}) (print {said})" (# (push pipe_out %0)))
	(defq pipe_said (apply (const cat) (cat (list "") pipe_out)))
	(unless (found? pipe_said "oops, on stderr") (++ pipe_lost))
	(and (found? pipe_said "oops, on stderr") (found? pipe_said "said") (++ pipe_both)))
(assert-eq "of 60 commands that say a thing on their stderr as they end, what not one says is lost" 0 pipe_lost)
(assert-eq "and each says what it said on its stdout as well" 60 pipe_both)

;the files of a tree that have a line of a pattern, by a farm of grep: what grep
;itself says of them
(defq fs_files (files-all "lib/task" '(".inc")) fs_found (files-search "farm-parts" :nil :nil :nil fs_files))
(assert-list-eq "files-search: those of them that have it" '("lib/task/cmd.inc") fs_found)
(assert-list-eq "in any case of letters, if asked" fs_found (files-search "FARM-PARTS" :nil :nil :t fs_files))
(assert-list-eq "and none of that case if not" '() (files-search "FARM-PARTS" :nil :nil :nil fs_files))
(assert-list-eq "a pattern of grep's" fs_found (files-search "^\\(defun farm-p" :nil :t :nil fs_files))
(assert-list-eq "a word whole" '() (files-search "farm-part" :t :nil :nil fs_files))
