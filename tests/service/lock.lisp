(report-header "Lock Service: History & Non-Spawning Ensure")
(import "service/lock/app.inc")

; --- Ensure lock service ---
(defq svc (ensure-lock-service))
(assert-true "ensure-lock-service returns netid" (and (str? svc) (= (length svc) 24)))

; --- a write lock and a read lock, claimed and released, for the history:
;the claims themselves are checked with the exclusive and shared ones below
(lock-claim-rpc "test/file/write_key" +lock_mode_write)
(lock-release-rpc "test/file/write_key")
(lock-claim-rpc "test/file/read_key" +lock_mode_read)
(lock-release-rpc "test/file/read_key")

; --- Lock history retrieval ---
(defq history (lock-history-rpc))
(assert-true "lock-history-rpc returns list" (seq? history))
(assert-true "lock-history contains write lock"
	(some (# (if (eql %0 "test/file/write_key (lock write)") %0)) history))
(assert-true "lock-history contains write unlock"
	(some (# (if (eql %0 "test/file/write_key (unlock write)") %0)) history))
(assert-true "lock-history contains read lock"
	(some (# (if (eql %0 "test/file/read_key (lock read)") %0)) history))
(assert-true "lock-history contains read unlock"
	(some (# (if (eql %0 "test/file/read_key (unlock read)") %0)) history))

; --- Test save and cat command locking ---
(import "lib/task/pipe.inc")

;a command proved to wait for the lock it takes: with the key held here it
;has not ended by twice the time it takes with nothing in its way, and it
;ends once the key is let go. The history can not prove it for a command
;that runs a while: the suite's other modules fill it faster. The hold is
;at most 3 seconds, other modules may want the key meanwhile
(defun lt-ended? (pipe)
	;what the command has said read away, :t once it has ended: the read
	;that takes the last of it turns the pipe's state off
	(while (and (get :state pipe) (. pipe :poll))
		(. pipe :read))
	(unless (get :state pipe)
		(. pipe :close)
		:t))

(defun lt-held-once (key mode cmd)
	; (lt-held-once key mode cmd) -> (:nil | :t us)
	;was it held up, and how long the look at that took
	(defq then (pii-time))
	(pipe-run cmd (lambda (&ignore) :nil))
	(defq free (- (pii-time) then) held (lock-claim-rpc key mode 30000000)
		start (pii-time) pipe (Pipe cmd) ended :nil then (+ start (min 3000000 (+ (* 2 free) 100000))))
	(. pipe :eof)
	(while (and (not ended) (< (pii-time) then))
		(task-sleep 10000)
		(setq ended (lt-ended? pipe)))
	(defq took (- (pii-time) start))
	(lock-release-rpc key)
	;its end is waited for, not timed
	(unless ended
		(while (. pipe :read))
		(. pipe :close))
	(list (and held (not ended)) took))
(defun lt-held-up? (key mode cmd)
	; (lt-held-up? key mode cmd) -> :t | :nil
	;a command gives up a lock after ten seconds and ends. On a loaded
	;machine this task may be kept from looking for longer than that, and
	;an end seen then says nothing: it is tried again
	(defq tries 0 said :nil)
	(until (or (first (setq said (lt-held-once key mode cmd))) (< (second said) 9000000) (= (++ tries) 5)))
	(first said))
(pipe-run "echo lock_test_data | save tests/scratch/tmp_lock_test.txt" (lambda (&ignore) :nil))
(pipe-run "cat tests/scratch/tmp_lock_test.txt" (lambda (&ignore) :nil))
;the history read before the rm, which takes a write lock of its own
(defq hist2 (lock-history-rpc))
(pipe-run "rm tests/scratch/tmp_lock_test.txt" (lambda (&ignore) :nil))
(assert-true "lock-history contains save write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_lock_test.txt (lock write)") %0)) hist2))
(assert-true "lock-history contains save write unlock"
	(some (# (if (eql %0 "tests/scratch/tmp_lock_test.txt (unlock write)") %0)) hist2))
(assert-true "lock-history contains cat read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_lock_test.txt (lock read)") %0)) hist2))
(assert-true "lock-history contains cat read unlock"
	(some (# (if (eql %0 "tests/scratch/tmp_lock_test.txt (unlock read)") %0)) hist2))

; --- Test cp, mv, dump, rle, lz4, rm locking ---
(pipe-run "echo cp_data | save tests/scratch/tmp_cp_src.txt" (lambda (&ignore) :nil))
(assert-true "cp waits for its source's read lock"
	(lt-held-up? "tests/scratch/tmp_cp_src.txt" +lock_mode_write "cp tests/scratch/tmp_cp_src.txt tests/scratch/tmp_cp_dst.txt"))
(pipe-run "mv tests/scratch/tmp_cp_dst.txt tests/scratch/tmp_mv_dst.txt" (lambda (&ignore) :nil))
(pipe-run "dump tests/scratch/tmp_mv_dst.txt" (lambda (&ignore) :nil))
(pipe-run "rle tests/scratch/tmp_mv_dst.txt" (lambda (&ignore) :nil))
(pipe-run "lz4 tests/scratch/tmp_mv_dst.txt" (lambda (&ignore) :nil))
(pipe-run "rm tests/scratch/tmp_cp_src.txt" (lambda (&ignore) :nil))
(pipe-run "rm tests/scratch/tmp_mv_dst.txt" (lambda (&ignore) :nil))

(defq hist3 (lock-history-rpc))
(assert-true "lock-history contains cp dst and mv src write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_cp_dst.txt (lock write)") %0)) hist3))
(assert-true "lock-history contains mv dst and its removal's write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_mv_dst.txt (lock write)") %0)) hist3))
(assert-true "lock-history contains dump read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_mv_dst.txt (lock read)") %0)) hist3))

; --- Test edit command locking ---
(pipe-run "echo original | save tests/scratch/tmp_edit.txt" (lambda (&ignore) :nil))
(pipe-run "edit -q -c (edit-delete) tests/scratch/tmp_edit.txt" (lambda (&ignore) :nil))
(pipe-run "rm tests/scratch/tmp_edit.txt" (lambda (&ignore) :nil))

(defq hist4 (lock-history-rpc))
(assert-true "lock-history contains edit read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_edit.txt (lock read)") %0)) hist4))
(assert-true "lock-history contains edit write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_edit.txt (lock write)") %0)) hist4))

; --- Test diff, patch, sed, huff locking ---
(pipe-run "echo line1 | save tests/scratch/tmp_da.txt" (lambda (&ignore) :nil))
(pipe-run "echo line2 | save tests/scratch/tmp_db.txt" (lambda (&ignore) :nil))
(pipe-run "diff tests/scratch/tmp_da.txt tests/scratch/tmp_db.txt" (lambda (&ignore) :nil))
(pipe-run "patch tests/scratch/tmp_da.txt tests/scratch/tmp_db.txt" (lambda (&ignore) :nil))
(pipe-run "sed -e line1 -r changed tests/scratch/tmp_da.txt" (lambda (&ignore) :nil))
(pipe-run "huff tests/scratch/tmp_da.txt" (lambda (&ignore) :nil))
(pipe-run "rm tests/scratch/tmp_da.txt" (lambda (&ignore) :nil))
(pipe-run "rm tests/scratch/tmp_db.txt" (lambda (&ignore) :nil))

(defq hist5 (lock-history-rpc))
(assert-true "lock-history contains diff, sed and huff read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_da.txt (lock read)") %0)) hist5))
(assert-true "lock-history contains patch read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_db.txt (lock read)") %0)) hist5))
(assert-true "lock-history contains rm da write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_da.txt (lock write)") %0)) hist5))
(assert-true "tests/scratch/tmp_da.txt removed" (not (file-stream "tests/scratch/tmp_da.txt")))
(assert-true "tests/scratch/tmp_db.txt removed" (not (file-stream "tests/scratch/tmp_db.txt")))

; --- Test trace command locking ---
(assert-true "trace waits for obj/vp/'s read lock"
	(lt-held-up? "obj/vp/" +lock_mode_write "trace sys/task/dump"))

; --- Test head and tail command locking ---
(pipe-run "echo test_line | save tests/scratch/tmp_head_tail.txt" (lambda (&ignore) :nil))
(pipe-run "head tests/scratch/tmp_head_tail.txt" (lambda (&ignore) :nil))
(pipe-run "tail tests/scratch/tmp_head_tail.txt" (lambda (&ignore) :nil))
(pipe-run "rm tests/scratch/tmp_head_tail.txt" (lambda (&ignore) :nil))

(defq hist9 (lock-history-rpc))
(assert-true "lock-history contains head and tail read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_head_tail.txt (lock read)") %0)) hist9))
(assert-true "lock-history contains head and tail read unlock"
	(some (# (if (eql %0 "tests/scratch/tmp_head_tail.txt (unlock read)") %0)) hist9))

; --- Test ctf command locking ---
(pipe-run "ctf fonts/Chess.ctf" (lambda (&ignore) :nil))
(defq hist10 (lock-history-rpc))
(assert-true "lock-history contains ctf read lock"
	(some (# (if (eql %0 "fonts/Chess.ctf (lock read)") %0)) hist10))
(assert-true "lock-history contains ctf read unlock"
	(some (# (if (eql %0 "fonts/Chess.ctf (unlock read)") %0)) hist10))

(pipe-run "cp fonts/Chess.ctf tests/scratch/tmp_font.ctf" (lambda (&ignore) :nil))
(pipe-run "ctf -c tests/scratch/tmp_font.ctf" (lambda (&ignore) :nil))
(defq hist11 (lock-history-rpc))
(assert-true "lock-history contains ctf convert write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_font.ctf (lock write)") %0)) hist11))
(assert-true "lock-history contains ctf convert write unlock"
	(some (# (if (eql %0 "tests/scratch/tmp_font.ctf (unlock write)") %0)) hist11))
(pipe-run "rm tests/scratch/tmp_font.ctf" (lambda (&ignore) :nil))

; --- Test with-lock macros ---
(defq res_write (with-write-lock "tests/scratch/tmp_macro_write.txt"
		(save "macro_data" "tests/scratch/tmp_macro_write.txt")
		42))
(assert-eq "with-write-lock returns body result" 42 res_write)

(defq res_read (with-read-lock "tests/scratch/tmp_macro_write.txt"
		(load "tests/scratch/tmp_macro_write.txt")))
(assert-eq "with-read-lock returns body result" "macro_data" res_read)

;the history read before the rm, which takes a write lock of its own
(defq hist12 (lock-history-rpc))
(pipe-run "rm tests/scratch/tmp_macro_write.txt" (lambda (&ignore) :nil))
(assert-true "lock-history contains macro write lock"
	(some (# (if (eql %0 "tests/scratch/tmp_macro_write.txt (lock write)") %0)) hist12))
(assert-true "lock-history contains macro write unlock"
	(some (# (if (eql %0 "tests/scratch/tmp_macro_write.txt (unlock write)") %0)) hist12))
(assert-true "lock-history contains macro read lock"
	(some (# (if (eql %0 "tests/scratch/tmp_macro_write.txt (lock read)") %0)) hist12))
(assert-true "lock-history contains macro read unlock"
	(some (# (if (eql %0 "tests/scratch/tmp_macro_write.txt (unlock read)") %0)) hist12))

(report-header "Lock Edges: contention, shared reads, key hierarchy, waiting claims, history cap")

;a claim that should be granted is waited for as long as it takes, it comes
;back as soon as it is granted: le_long is longer than the suite waits for a
;module, so one that never comes is the suite's to report, not a check that
;fails. A claim that can not be granted waits only le_wait, then gives :nil.
(defq le_wait 30000 le_long 30000000)

(defun le-claim (key &optional mode)
	; claim a lock that should be free
	(lock-claim-rpc key mode le_long))

(defun le-blocked (key &optional mode)
	; try for a lock that should be held, :t if it could not be got
	(not (lock-claim-rpc key mode le_wait)))

(defun le-ask (key &optional mode)
	; send a claim and do not wait for it, gives the mailbox the grant comes to
	(defq mbox (mail-mbox))
	(mail-send (ensure-lock-service) (setf-> (cat (str-alloc +lock_claim_size) key)
			(+lock_rpc_reply_id mbox)
			(+lock_rpc_type +lock_type_claim)
			(+lock_rpc_mode (ifn mode +lock_mode_write))
			(+lock_rpc_timeout le_long)))
	mbox)

(defun le-granted? (mbox &optional wait)
	(if (mail-read-timeout mbox (ifn wait le_long)) :t :nil))

(defun le-waiting? (mbox)
	; :t if a claim sent with le-ask has not been granted yet
	(not (le-granted? mbox le_wait)))

; --- a write lock is exclusive ---
;a claim that times out must not be left held, the later claims of the
;same key here would then fail
(test-cases
	(le-claim "le/w") :t
	(le-blocked "le/w") :t
	(le-blocked "le/w" +lock_mode_read) :t
	(lock-release-rpc "le/w") :t
	(le-claim "le/w") :t
	(lock-release-rpc "le/w") :t)

; --- read locks are shared, and each must be released before a write ---
(test-cases
	(le-claim "le/r" +lock_mode_read) :t
	(le-claim "le/r" +lock_mode_read) :t
	(le-blocked "le/r") :t
	(lock-release-rpc "le/r") :t
	(le-blocked "le/r") :t
	(lock-release-rpc "le/r") :t
	(le-claim "le/r") :t
	(lock-release-rpc "le/r") :t)

; --- keys are paths, a lock covers what is above and below it ---
(test-cases
	(le-claim "le/p/a") :t
	(le-blocked "le/p/a/b") :t
	(le-blocked "le/p") :t
	;a sibling is free
	(le-claim "le/p/b") :t
	(lock-release-rpc "le/p/b") :t
	(lock-release-rpc "le/p/a") :t
	(le-claim "le/p") :t
	(lock-release-rpc "le/p") :t
	;empty parts of a path are ignored
	(le-claim "le//q") :t
	(le-blocked "le/q") :t
	(lock-release-rpc "le//q") :t
	;a key can hold spaces
	(le-claim "le/a b") :t
	(lock-release-rpc "le/a b") :t)

;the empty key, the root, is tested on its own, tests/solo/lock_root.lisp

; --- releasing a key that is not held is harmless ---
(test-cases
	(lock-release-rpc "le/never_held") :t
	(lock-release-rpc "le/never_held") :t
	(le-claim "le/never_held") :t
	(lock-release-rpc "le/never_held") :t)

; --- a claim that is waiting is granted when the lock is released ---
(le-claim "le/q1")
(defq le_mbox (le-ask "le/q1"))
(assert-eq "waiting claim, not yet" :t (le-waiting? le_mbox))
(lock-release-rpc "le/q1")
(assert-eq "waiting claim, granted on release" :t (le-granted? le_mbox))
(lock-release-rpc "le/q1")

;a cancel can come before its claim, mail has no order over more than one
;route. The claim is dropped as it comes: granted when the lock is let go,
;it would be held by nobody, and the next claim would wait out its lease
(le-claim "le/race")
(defq le_late (mail-mbox))
(mail-send (ensure-lock-service) (setf-> (cat (str-alloc +lock_cancel_size) "le/race")
		(+lock_rpc_reply_id le_late)
		(+lock_rpc_type +lock_type_cancel)
		(+lock_rpc_mode +lock_mode_write)))
(mail-send (ensure-lock-service) (setf-> (cat (str-alloc +lock_claim_size) "le/race")
		(+lock_rpc_reply_id le_late)
		(+lock_rpc_type +lock_type_claim)
		(+lock_rpc_mode +lock_mode_write)
		(+lock_rpc_timeout le_long)))
(lock-release-rpc "le/race")
(assert-eq "a claim that comes after its cancel is not granted" :t (le-claim "le/race"))
(assert-eq "nor told it was" :nil (mail-read-timeout le_late 100000))
(lock-release-rpc "le/race")

;a waiting write is not overtaken by a later read. Two messages sent one
;after the other can arrive the other way round, where there is more than
;one route between the nodes, so see the write is waiting before the read
;is sent.
(le-claim "le/q2" +lock_mode_read)
(defq le_write (le-ask "le/q2") le_write_waits (le-waiting? le_write)
	le_read (le-ask "le/q2" +lock_mode_read))
(assert-list-eq "queue, both wait" '(:t :t) (list le_write_waits (le-waiting? le_read)))
(lock-release-rpc "le/q2")
(assert-list-eq "queue, write first" '(:t :t) (list (le-granted? le_write) (le-waiting? le_read)))
(lock-release-rpc "le/q2")
(assert-eq "queue, then the read" :t (le-granted? le_read))
(lock-release-rpc "le/q2")

; --- the with-lock macros ---
(assert-eq "with-lock gives the body result" 42 (with-lock ("le/m" :nil le_long) 42))
(assert-eq "with-lock with no key does nothing" :nil (with-lock (:nil) 42))
(assert-eq "nested read locks on one key" 7
	(with-read-lock ("le/m" le_long) (with-read-lock ("le/m" le_long) 7)))
(assert-eq "nested write locks on other keys" 8
	(with-write-lock ("le/m" le_long) (with-write-lock ("le/m2" le_long) 8)))
;a second write lock on the same key can never be granted, so times out
(assert-eq "nested write locks on one key" :nil
	(with-write-lock ("le/m" le_long) (with-write-lock ("le/m" le_wait) 9)))

;when the lock is not got the body is not run
(le-claim "le/m3")
(defq le_ran :nil)
(assert-eq "with-lock times out" :nil (with-lock ("le/m3" :nil le_wait) (setq le_ran :t) 42))
(assert-eq "with-lock body not run" :nil le_ran)
(lock-release-rpc "le/m3")

;an error in the body lets the lock go, and goes on up
(assert-error "with-lock passes an error on" (with-write-lock ("le/m4" le_long) (throw "le/m4, a test" 0)) {le/m4, a test})
;the lock is free again, so this claim is one that should be granted
(assert-eq "with-lock lets go as an error passes" 42 (with-write-lock ("le/m4" le_long) 42))

; --- the history holds only the last +lock_max_history entries ---
(times +lock_max_history (le-claim "le/h") (lock-release-rpc "le/h"))
(le-claim "le/h_last")
(lock-release-rpc "le/h_last")
(defq le_history (lock-history-rpc))
(assert-eq "history is capped" +lock_max_history (length le_history))
;the service is the one for the whole network, and another task may
;claim a lock while this looks, a shader being assembled does. So the
;last claim made here is looked for near the end, not just at it
(defq le_unlock (rfind "le/h_last (unlock write)" le_history)
	le_lock (rfind "le/h_last (lock write)" le_history))
(assert-true "history has the newest, near its end"
	(and le_unlock (> le_unlock (- (length le_history) 64))))
(assert-true "history is in order" (and le_lock le_unlock (< le_lock le_unlock)))
