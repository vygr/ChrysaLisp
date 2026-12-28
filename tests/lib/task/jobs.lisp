(report-header "System: jobs, a queue of work over a farm of children")

(import "lib/task/jobs.inc")

(structure +work +job_size
	(long num die wait))

(structure +work_reply +job_reply_size
	(long num))

(enums +jt 0
	(enum task reply timer))

(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox))
	jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 4))

(defun jt-work (num &optional die wait)
	(setf-> (str-alloc +work_size) (+work_num num) (+work_die (if die 1 0)) (+work_wait (ifn wait 0))))

(defun jt-state ()
	; (jt-state) -> str
	;what the farm holds: the jobs out and queued, and each child, its key,
	;if it has said it is up, if it has a job, and for how long
	(defq now (pii-time) lines (list (cat "out " (str (. jobs :out))
			" queued " (str (length (get :queue jobs))))))
	(. (get :farm jobs) :each (lambda (key val)
			(push lines (cat "child " (str key) (if (get :child val) " up" " not up")
				(if (get :job val) " has a job" " no job") " "
				(str (/ (- now (ifn (get :timestamp val) now)) +second)) "s"))))
	(join lines ", "))

(defun jt-run (work &optional done patience)
	;add the work and take the answers till none are out, or done says
	;so, as long as that takes. The numbers that came back, sorted.
	;patience is how long a child has for a job, to start with, before it
	;is taken to be dead and the job put back: given again the job is given
	;twice as long, so a child that is only slow, on a small machine with
	;every test running at once, is not taken for a dead one for ever. The
	;run that has a job kill its child gives its own, short. A wait that
	;goes on past 10 s says, every 10 s, what it has heard, the last few,
	;and what the farm holds
	(defq got (list) left :t patience (ifn patience 10000000)
		heard (list) began (pii-time) noted (pii-time))
	(. jobs :add work)
	(while (and left (nand done (done)))
		(mail-timeout (elem-get jt_select +jt_timer) 200000 0)
		(defq msg (mail-read (elem-get jt_select (defq idx (mail-select jt_select)))))
		(case idx
			(+jt_task
				(push heard (cat "up " (str (getf msg +kn_msg_key))))
				(. jobs :launched msg))
			(+jt_reply
				(push heard (cat "reply " (str (getf msg +job_reply_key))))
				(when (defq out (. jobs :answered msg))
					(push got (getf msg +work_reply_num))
					(if (= out 0) (setq left :nil))))
			(:t (. jobs :refresh patience)
				(when (> (- (pii-time) noted) (const (* 10 +second)))
					(setq noted (pii-time))
					(test-note (cat "waiting " (str (/ (- noted began) +second)) "s, "
						(jt-state) ", heard " (join (slice heard (max 0 (- (length heard) 6)) -1) " ")))))))
	(mail-timeout (elem-get jt_select +jt_timer) 0 0)
	(sort got (const -)))

(assert-eq "children" 4 (. jobs :size))
(assert-eq "nothing out" 0 (. jobs :out))
(assert-list-eq "every job answered, once" (map! (# (* 2 (!))) '() 0 40)
	(jt-run (map! (# (jt-work (!))) '() 0 40)))
(assert-eq "none out after" 0 (. jobs :out))
(assert-list-eq "and again on the same children" '(200 202 204)
	(jt-run (map (const jt-work) '(100 101 102))))

;every child started again, the queue emptied, and they work as before
(. jobs :restart)
(assert-eq "restart empties the queue" 0 (. jobs :out))
(assert-list-eq "after a restart" '(2 4 6 8) (jt-run (map (const jt-work) '(1 2 3 4))))

;a job its child dies of is put back, again and again, and is counted,
;which is how a job no child can do is told from a slow one
(assert-eq "no job has been put back" 0 (. jobs :tries))
;it is run till the two that can be done are, and the other has been
;put back twice, however long a slow machine takes over that
(assert-list-eq "the jobs beside one that kills its child" '(10 12)
	(jt-run (list (jt-work 5) (jt-work 99 :t) (jt-work 6))
		;check off, it is jt-run's own got that is read, on purpose
		(# (and (= (length got) 2) (>= (. jobs :tries) 2))) 1000000))
(assert-eq "the one that kills is still out" 1 (. jobs :out))
(assert-true "and has been tried more than once" (>= (. jobs :tries) 2))
(. jobs :restart)
(assert-eq "a restart forgets the count" 0 (. jobs :tries))
(. jobs :close)
(assert-eq "close" 0 (. jobs :out))

;a herd, on the nodes of this machine, two and one more for each node
;past the first, and no more than three. New mailboxes: the farm before
;had a job that kills its child, and a child of it that was being started
;again as it closed says so late, to the mailbox it was given. Told to
;this farm, a child with that key is taken to be that one, which is gone,
;and the job given to it is not done. Once in 14 runs on the Pi
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) '(3 2)))
(assert-eq "a herd" (min 3 (inc (length (lisp-nodes :t)))) (. jobs :size))
(assert-list-eq "a herd does the work" '(2 4 6) (jt-run (map (const jt-work) '(1 2 3))))
(. jobs :close)

;a child kept off this node and off the nodes named too, if this machine
;has others still: one child, away from this node and the first of the
;others
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox))
	jt_others (filter (# (nql %0 (task-nodeid))) (lisp-nodes :t))
	jt_off (if (nempty? jt_others) (list (first jt_others)) (list)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) '(1) jt_off)
	jt_msg (mail-read (elem-get jt_select +jt_task))
	jt_node (task-nodeid (getf jt_msg +kn_msg_reply_id)))
(. jobs :launched jt_msg)
(assert-true "a child kept off this node and a node named, if there are others"
	(or (< (length jt_others) 2) (nor (eql jt_node (task-nodeid)) (find jt_node jt_off))))
(assert-true "on the node named if that is the only other, not on this one"
	(or (/= (length jt_others) 1) (eql jt_node (first jt_others))))
(assert-list-eq "and it works" '(2) (jt-run (map (const jt-work) '(1))))
(. jobs :close)

;children kept away from this node, if this machine has another. New
;mailboxes, so that no word of a child of the farms before is taken for
;one of these
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) '(3 3 0) :t)
	jt_nodes (list))
(while (< (length jt_nodes) 3)
	(defq jt_msg (mail-read (elem-get jt_select +jt_task)))
	(push jt_nodes (task-nodeid (getf jt_msg +kn_msg_reply_id)))
	(. jobs :launched jt_msg))
(assert-eq "three children kept away" 3 (length jt_nodes))
(assert-true "none of them on this node, if there is another"
	(or (<= (length (lisp-nodes :t)) 1) (notany (# (eql %0 (task-nodeid))) jt_nodes)))
(assert-list-eq "and they work" '(2 4 6) (jt-run (map (const jt-work) '(1 2 3))))
;answers moved to another mailbox, and the old one let go of: work that is
;out is forgotten, and what it answers, late, comes nowhere
(. jobs :add (map (const jt-work) '(20 21 22 23 24 25)))
(elem-set jt_select +jt_reply (mail-mbox))
(. jobs :reply_to (elem-get jt_select +jt_reply))
(assert-eq "moved to another mailbox, nothing is out, though six were" 0 (. jobs :out))
(assert-list-eq "work given after is answered there, and none of the six that were forgotten is among it" '(2 4 6)
	(jt-run (map (const jt-work) '(1 2 3))))
(task-sleep 300000)
(assert-eq "nor does one come in late" :nil (mail-poll (list (elem-get jt_select +jt_reply))))

;the farm let go of with work out, as an app does when its work stops, and
;a new one, on the new mailboxes, does the next: nothing of the old comes
;to it
(. jobs :add (map (const jt-work) '(30 31 32 33)))
(defq jt_old (list (elem-get jt_select +jt_task) (elem-get jt_select +jt_reply)))
(assert-eq "a farm let go of is :nil" :nil (setq jobs (jobs-end jobs jt_select +jt_task +jt_reply)))
(defq jt_new (list (elem-get jt_select +jt_task) (elem-get jt_select +jt_reply)))
(assert-true "and its two mailboxes are new ones" (notany (const eql) jt_old jt_new))
(assert-eq "none to let go of is :nil too" :nil (jobs-end jobs jt_select +jt_task +jt_reply))
(assert-true "and the mailboxes are left as they are"
	(every (const eql) jt_new (list (elem-get jt_select +jt_task) (elem-get jt_select +jt_reply))))
(setq jobs (Jobs "tests/system/data/jobs_child.lisp"
	(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 2))
(assert-list-eq "a new farm does the next work, and none of the old's is among it" '(2 4 6)
	(jt-run (map (const jt-work) '(1 2 3))))
(task-sleep 300000)
(assert-eq "nor does any of it come in late" :nil (mail-poll (list (elem-get jt_select +jt_reply))))
(. jobs :close)

;a child that goes of its own accord says so, and a job given to it as it
;went is not lost: it goes to another as soon as the farm is told. One
;child, so it is the one each job goes to. Neither side can know the
;other is there: should the child go before its first job or the farm's
;hello reaches it, a busy machine, it can not say so, and the job is put
;back when the farm has heard nothing of it for its patience, a short one
;here. That is counted as a try, and the count is let go of after, it is the job
;given as the child went that is to be not counted
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_going_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 1))
(assert-list-eq "a child that will go does the work" '(2) (jt-run (list (jt-work 1)) :nil 10000000))
(. jobs :clear)
;it has nothing now, and goes, and says so
(defq jt_going (mail-read (elem-get jt_select +jt_reply)))
(assert-true "a child with nothing to do goes, and says it has"
	(and jt_going (/= 0 (logand (getf jt_going +job_reply_key) +job_going))))
;the farm has not heard yet, so a job is given to the child that has gone
(. jobs :add (list (jt-work 7)))
(assert-eq "a job given to it after it went is out" 1 (. jobs :out))
(assert-eq "and is not answered" :nil (mail-read-timeout (elem-get jt_select +jt_reply) 500000))
;told, the farm puts the job back and starts the child again
(assert-eq "what it said is no answer" :nil (. jobs :answered jt_going))
(assert-eq "the job given to the child that went was not counted as tried" 0 (. jobs :tries))
;the one started after it may go too before its job comes, on a busy
;machine, having had nothing for its 2s, and say nothing, as it has heard
;nothing:
;then the job's time is up, and it is given again, counted. It was a wait of
;the patience of the farm, once 600s and on the emulator 6000s, every node
;idle
(assert-list-eq "and the job it was given is done by the one started after it" '(14) (jt-run (list)))
(. jobs :close)

;a child that has never had a job says it goes as well, told whose it is
;as it came up, so the farm gives it no job once it has gone: of two, the
;one the work never came to, and the job after it has gone done at once,
;with none given again. That one was given it, and it waited the farm's
;patience, 30s in Armour, all but the first of its children long gone
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_going_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 1))
(. jobs :launched (mail-read (elem-get jt_select +jt_task)))
(defq jt_going (mail-read-timeout (elem-get jt_select +jt_reply) (* 20 +second)))
(assert-true "a child that had no job goes, and says it has"
	(and jt_going (/= 0 (logand (getf jt_going +job_reply_key) +job_going))))
(assert-eq "what it said is no answer" :nil (. jobs :answered jt_going))
;with nothing for one to do none is started in its place, refreshed or
;not, till there is: then it is, and does it, with none given again
(. jobs :refresh 10000000)
(assert-eq "none is there" 0 (. (get :farm jobs) :size))
(assert-eq "the farm is for as many as it was" 1 (. jobs :size))
(assert-list-eq "work brings one back" '(10) (jt-run (list (jt-work 5)) :nil 10000000))
(. jobs :close)

;a herd the same: each goes, and as many come back as there are jobs for,
;no more than it had
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_going_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) '(3 3)))
(times 3 (. jobs :launched (mail-read (elem-get jt_select +jt_task))))
(times 3 (. jobs :answered (mail-read (elem-get jt_select +jt_reply))))
(. jobs :refresh 10000000)
(assert-eq "a herd with nothing to do dissolves" 0 (. (get :farm jobs) :size))
(. jobs :add (list (jt-work 1) (jt-work 2)))
(assert-eq "two jobs bring two back" 2 (. (get :farm jobs) :size))
(. jobs :add (list (jt-work 3) (jt-work 4) (jt-work 5) (jt-work 6)))
(assert-eq "more than it had, all of it" 3 (. (get :farm jobs) :size))
(assert-list-eq "and the work is done" '(2 4 6 8 10 12) (sort (jt-run (list) :nil 10000000) (const -)))
(. jobs :close)

;a child that says it can not do the work where it is: the node is left out,
;and the job is done by the one started after it, not counted as tried
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 1))
(defq jt_up (mail-read (elem-get jt_select +jt_task)) jt_key (getf jt_up +kn_msg_key)
	jt_node (task-nodeid (getf jt_up +kn_msg_reply_id)))
(. jobs :launched jt_up)
(. jobs :add (list (jt-work 8)))
(. jobs :cannot (setf-> (str-alloc +job_reply_size) (+job_reply_key jt_key)))
(assert-true "its node is not asked again" (find jt_node (. (get :farm jobs) :refused)))
(assert-eq "its job is still out" 1 (. jobs :out))
(assert-list-eq "and is done by the one started after it" '(16) (jt-run (list)))
(assert-eq "the job of the child that could not was not counted as tried" 0 (. jobs :tries))
(. jobs :close)

;the patience slides: a job slower than the patience to start with is given
;again, each time with twice the time, till it has enough; it is done, and
;given again only a few times, never for ever. A farm of one child, a
;patience to start with of 200ms, a job of 1s: 200, 400 and 800ms are short,
;1600ms is not, so three times, more if the machine is slow to start the
;child again. Not held to more than none: on a busy machine this task may
;not run till the answer has come, and that is read before the timer
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 1))
(assert-list-eq "a job slower than the patience to start with is done" '(18)
	(jt-run (list (jt-work 9 :nil 1000000)) :nil 200000))
(bind '(jt_again &ignore) (. jobs :again))
(test-note (cat "given again " (str (. jobs :again))))
(assert-eq "and was given again a few times at most" :t (or (<= jt_again 8) (. jobs :again)))
(. jobs :close)

;jobs that all take longer than it, each slides by itself, and all are done
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 2))
(assert-list-eq "jobs all slower than the patience to start with are all done" '(20 22 24)
	(jt-run (map (# (jt-work %0 :nil 600000)) '(10 11 12)) :nil 100000))
(bind '(jt_again &ignore) (. jobs :again))
(test-note (cat "given again " (str (. jobs :again))))
(assert-eq "each given again a few times at most" :t (or (<= jt_again 24) (. jobs :again)))
(. jobs :close)

;the same with the children on this node, where a job mailed is the str
;itself: a job given again while the child it was given to first is still
;at work on it is a copy, so that child's answer is to the key it was
;given, and is let be, not taken for the answer of the next job
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 2 :here))
(assert-list-eq "jobs given again on this node are each answered once, by their own" '(20 22 24)
	(jt-run (map (# (jt-work %0 :nil 600000)) '(10 11 12)) :nil 100000))
(. jobs :close)

;a patience to start with shorter than a child takes to come up, the farm
;looked at each 1ms with a patience of 1ms: a child started again before
;it was up gives the next twice the time, so one comes up in the end, and
;does the work. Those started again come up later to a farm that has
;forgotten them, and go when they have had nothing for their idle time.
;How many are started again is not held to more than none: on a busy
;machine this task may not run till the word that the child is up has
;come, and that is read before the timer. lib/task/global counts them, by
;times it sets
(defq jt_select (list (mail-mbox) (mail-mbox) (mail-mbox)))
(defq jobs (Jobs "tests/system/data/jobs_child.lisp"
		(elem-get jt_select +jt_task) (elem-get jt_select +jt_reply) 1)
	jt_got :nil)
(. jobs :add (list (jt-work 13)))
(until jt_got
	(mail-timeout (elem-get jt_select +jt_timer) 1000 0)
	(defq msg (mail-read (elem-get jt_select (defq idx (mail-select jt_select)))))
	(case idx
		(+jt_task (. jobs :launched msg))
		(+jt_reply (if (. jobs :answered msg) (setq jt_got (getf msg +work_reply_num))))
		(:t (. jobs :refresh 1000))))
(mail-timeout (elem-get jt_select +jt_timer) 0 0)
(assert-eq "a child slow to come up is not started again for ever" 26 jt_got)
(bind '(& jt_misses) (. jobs :again))
(test-note (cat "given again " (str (. jobs :again))))
(assert-eq "it was started again only till it had time" :t
	(or (<= jt_misses 20) (. jobs :again)))
(. jobs :close)
