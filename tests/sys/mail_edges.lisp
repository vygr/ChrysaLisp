(report-header "Mail Edges: empty messages, order, polling, timeouts")

; --- mailboxes ---
(defq me_a (mail-mbox) me_b (mail-mbox))
(assert-eq "mailbox id length" 24 (length me_a))
(assert-true "new mailboxes differ" (nql me_a me_b))
(assert-true "task mailbox is constant" (eql (task-mbox) (task-mbox)))
(assert-eq "node id length" 16 (length (task-nodeid (task-mbox))))
(assert-true "task mailbox is valid" (mail-validate (task-mbox)))

; --- messages arrive whole and in order. One sent and read is how every
;batch of the suite says how it went, so that is not checked here ---
(mail-send me_a "x")
(mail-read me_a)
(mail-send me_a "")
(assert-eq "empty message" "" (mail-read me_a))
(mail-send me_a "a")
(mail-send me_a "b")
(assert-eq "order first" "a" (mail-read me_a))
(assert-eq "order second" "b" (mail-read me_a))

; --- poll and select give the index of a mailbox with mail ---
(assert-eq "poll nothing" :nil (mail-poll (list me_a me_b)))
(mail-send me_b "x")
(assert-eq "poll second" 1 (mail-poll (list me_a me_b)))
(assert-eq "poll does not read" 1 (mail-poll (list me_a me_b)))
(assert-eq "select second" 1 (mail-select (list me_a me_b)))
(assert-eq "read after select" "x" (mail-read me_b))
(assert-eq "poll after read" :nil (mail-poll (list me_a me_b)))
(mail-send me_b "x")
(assert-list-eq "mail-waiting?, of a mailbox with mail and one with none" '(:nil :t) (list (mail-waiting? me_a) (mail-waiting? me_b)))
(mail-read me_b)
(assert-eq "mail-waiting?, none once it is read" :nil (mail-waiting? me_b))

; --- timeouts ---
(assert-eq "read timeout on an empty mailbox" :nil (mail-read-timeout me_a 1000))
;a timed read that gets its mail cancels its timer, so a run of them, each
;with a long timeout, leaves nothing behind to slow the next
(defq me_cnt 0)
(times 2000 (mail-send me_a "t") (if (eql (mail-read-timeout me_a (* 60 +second)) "t") (++ me_cnt)))
(assert-eq "a run of timed reads that all get mail" 2000 me_cnt)
(assert-eq "and the mailbox is empty after" :nil (mail-read-timeout me_a 1000))
(mail-timeout me_a 1000 7)
(assert-true "a timer wakes a read" (mail-read me_a))
;a mailbox can have more than one timeout, each set adds one, and each
;comes with the id it was set with, the soonest first whatever order they
;were set in. A time of 0 takes them all away, and those of no other mailbox
;a timeout that comes is waited for by reading it, mail-read waiting for its
;mail and never for a time, and the count of those that must come is known;
;one that should not have comes before +me_guard, set to come later than any
;of them, so a read till the guard reads all that did come and no more. Each
;is posted by the kernel when its time comes, soonest first, so the guard
;comes last. The ones to be cancelled are set 100ms and 200ms off, time to
;spare for the cancel to come first on any machine, and the guard after
(defq +me_guard 20)
(defun me-read (mbox count)
	(defq out (list))
	(times count (push out (getf (mail-read mbox) +mail_timeout_id)))
	out)
(defun me-read-till (mbox guard_id)
	(defq out (list) id 0)
	(while (/= guard_id (setq id (getf (mail-read mbox) +mail_timeout_id)))
		(push out id))
	out)
(defq me_t1 (mail-mbox) me_t2 (mail-mbox))
(mail-timeout me_t1 3000 3) (mail-timeout me_t1 1000 1) (mail-timeout me_t1 2000 2)
(assert-list-eq "three timeouts on one mailbox all come, the soonest first" '(1 2 3) (me-read me_t1 3))
(mail-timeout me_t1 100000 1) (mail-timeout me_t2 100000 9)
(mail-timeout me_t1 200000 2) (mail-timeout me_t2 200000 8)
(mail-timeout me_t1 0 0)
(mail-timeout me_t1 300000 +me_guard)
(assert-list-eq "a cancel takes away every one the mailbox has" '() (me-read-till me_t1 +me_guard))
(assert-list-eq "and leaves those of another mailbox, set between them" '(9 8) (me-read me_t2 2))
(mail-timeout me_t1 0 0)
(mail-timeout me_t1 1000 5)
(mail-timeout me_t1 10000 +me_guard)
(assert-list-eq "a cancel of none is nothing, and one set after it comes" '(5) (me-read-till me_t1 +me_guard))
(defq me_t0 (pii-time))
(task-sleep 2000)
(assert-true "sleep is at least as long as asked" (>= (- (pii-time) me_t0) 2000))
(assert-true "sleep 0 gives way and returns" (task-sleep 0))

; --- services ---
(assert-list-eq "enquire a service that is not there" '() (mail-enquire "MailEdgeNoSuchService"))
(defq me_key (mail-declare me_a "MailEdgeService" "info"))
(assert-eq "declared service is found" 1 (length (mail-enquire "MailEdgeService")))
(setq me_key :nil)
(assert-eq "an entry let go of, the service is gone" 0 (length (mail-enquire "MailEdgeService")))
(defq me_key (mail-declare me_a "MailEdgeService" "info"))
(assert-true "an entry is a str, by the subclass test" (str? me_key))
(assert-eq "and not a plain one" :nil (str?? me_key))
(undef (env) 'me_key)
(assert-eq "and gone when its name goes" 0 (length (mail-enquire "MailEdgeService")))
(defun me-throws ()
	(defq key (mail-declare (task-mbox) "MailEdgeThrow" "info"))
	(throw "me-throws, a test" 0))
(assert-error "an error goes up past a name said" (me-throws) {me-throws, a test})
(assert-eq "and when an error goes up past it" 0 (length (mail-enquire "MailEdgeThrow")))

;what is said as a name, taken apart: the mailbox, the machine, and what it
;says of itself as it was said. Not one of a longer name
(defq me_key (mail-declare me_a "MailEdgeSaid" "one, two,,three") me_more (mail-declare me_a "MailEdgeSaidMore" "x"))
(assert-eq "one of that name" 1 (length (mail-entries "MailEdgeSaid")))
(assert-eq "its mailbox" (hex-encode me_a) (hex-encode (first (first (mail-entries "MailEdgeSaid")))))
(assert-eq "what it says, commas and all" "one, two,,three" (third (first (mail-entries "MailEdgeSaid"))))
(assert-eq "the mailbox in hex is as the entry has it" (hex-encode me_a)
	(second (split (first (mail-enquire "MailEdgeSaid,")) ",")))
(setq me_key (mail-declare me_a "MailEdgeSaid" "") me_more :nil)
(assert-eq "one that says nothing" "" (third (first (mail-entries "MailEdgeSaid"))))
(setq me_key :nil)
(assert-list-eq "none of that name" '() (mail-entries "MailEdgeSaid"))

;a service asked, the mailbox of the answer put where every request has it.
;It says back what it was sent after that, and nothing to "hush"
(save (cat "(while (defq m (mail-read-timeout (task-mbox) 5000000)) (defq said (slice m +net_id_size -1))"
	" (unless (eql said \qhush\q) (mail-send (slice m 0 +net_id_size) said)))") "tests/scratch/zz_ask.lisp")
(defq me_svc (open-child "tests/scratch/zz_ask.lisp" +kn_call_pin) me_request (cat (str-alloc +net_id_size) "what"))
(assert-eq "what a service answers" "what" (mail-ask me_svc me_request))
(assert-eq "and again, the request as it was" "what" (mail-ask me_svc me_request 5000000))
(assert-eq "none in the time" :nil (mail-ask me_svc (cat (str-alloc +net_id_size) "hush") 1000))
(assert-eq "no service" :nil (mail-ask :nil me_request))
(pii-remove "tests/scratch/zz_ask.lisp")

;what a child is told first
(save "(defq m (child-said)) (mail-send (hex-decode m) \qheard\q)" "tests/scratch/zz_said.lisp")
(defq me_heard (mail-mbox))
(mail-send (open-child "tests/scratch/zz_said.lisp" +kn_call_pin) (hex-encode me_heard))
(assert-eq "a child told what to do" "heard" (mail-read-timeout me_heard (* 5 +second)))
(pii-remove "tests/scratch/zz_said.lisp")

;a message is a string, not a list
(assert-error "send a list" (mail-send me_a (list 1 2)) {(mail-send mbox str) wrong_types})

;one said as a name on this node whose task is still there, (mail-here)
(defq me_said (mail-declare (task-mbox) "ZzHere" "a test"))
(assert-eq "one said here that is here is had" (hex-encode (task-mbox)) (hex-encode (mail-here "ZzHere")))
(assert-eq "and is the service to use" (hex-encode (task-mbox)) (hex-encode (mail-service "ZzHere")))
(undef (env) 'me_said)
;a task that ends lets go of its entry, and the service is forgotten, no
;(mail-forget) needed: it is seen while the task is there, and is gone after
(save "(defq e (mail-declare (task-mbox) \qZzGone\q \qa test\q)) (mail-read (task-mbox))" "tests/scratch/zz_gone.lisp")
(defq me_gone (open-child "tests/scratch/zz_gone.lisp" +kn_call_pin))
(while (empty? (mail-enquire "ZzGone,")) (task-sleep 20000))
(mail-send me_gone "")
(while (nempty? (mail-enquire "ZzGone,")) (task-sleep 20000))
(assert-list-eq "one whose task has ended is not said, here, nor a service to use" '(:nil :nil :nil)
	(list (nempty? (mail-enquire "ZzGone,")) (mail-here "ZzGone") (mail-service "ZzGone")))
(pii-remove "tests/scratch/zz_gone.lisp")
(undef (env) 'me_gone)

; --- what a task can ask of its node ---
(assert-true "load-path" (str? (load-path)))
(assert-true "task-flags" (num? (task-flags)))
(assert-true "task-count" (num? (task-count 0)))
(assert-true "pii-dirlist" (str? (pii-dirlist ".")))
(assert-true "mail-nodes" (seq? (mail-nodes)))
(assert-true "abi" (sym? (abi)))
;a top-level form run as a child replies by mail
(defq me_reply (mail-mbox))
(defq me_code (cat
		"(mail-send (hex-decode \q" (hex-encode me_reply) "\q) \qworld\q)"))
(defq me_child (open-child me_code +kn_call_run))
(assert-true "open-child inline top-level started" (/= 0 (get-long me_child 0)))
(assert-eq "open-child inline top-level message reply" "world" (mail-read me_reply))
