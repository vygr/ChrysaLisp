;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; jobs, a queue of work handed out to a farm of children
;
; A job is a message. It starts with a +job, the key of the child it is
; given to and the mailbox the answer goes to, and what follows is the
; app's own. A child does the job and sends an answer that starts with
; a +job_reply, the key it was given. An empty message tells a child to
; go, and a child with nothing to do for a while goes of its own accord.
;
; The app has a mailbox for the word that a child has started and one
; for the answers, and passes what comes in on them to (:launched) and
; (:answered). A child that dies, or takes too long, is started again
; by (:refresh), and its job goes back on the queue. A child that goes of
; its own accord, (job-child), says so on the reply mailbox, and a job
; given it as it went goes back on the queue at once. One that comes up
; with no job waiting is sent a +job alone, its key marked +job_hello, so
; it knows whose it is and can say so before it has had a job: one that
; could not was given jobs long after it had gone, each waiting out the
; farm's patience. With no job waiting as it goes none is started in its
; place, till there is one for it: a farm with nothing to do dissolves, if
; it is let go of or not, and comes back as its work does.
;
; How long is too long slides. The timeout (:refresh) is given is the
; patience to start with, a few times a job of the slowest machine. A job
; is given that, doubled for each time that job has come back, and a child
; coming up that, doubled for each child of the farm started again before
; it was up, lib/task/farm.inc. A patience too short costs a try or two,
; never a loop.
;
; A farm lasts while its work goes on. When the work stops, a pause, a
; reset, another way of doing it taking over, the app lets the farm go,
; (jobs-end), and makes a new one for the next work.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./farm.inc")
(import "./local.inc")

(structure +job 0
	(long key)
	(netid reply))

(structure +job_reply 0
	(long key))

;a reply whose key has this in it is a child saying it has gone
(defq +job_going 0x4000000000000000)

;a job whose key has this in it is no job, but a farm saying whose a child is
(defq +job_hello 0x2000000000000000)

(defun job-child (timeout fn_work)
	; (job-child timeout fn_work)
	;the loop of a child of a farm. Each job that comes is given to
	;fn_work, (fn_work msg mbox), with the mailbox it came to, till the
	;child is told to go, an empty message, or has had nothing for
	;timeout. Going of its own accord, a child tells its farm, which it
	;knows by the last job it had, or by its hello, +job_hello, so a job
	;sent to it as it went is not lost
	(defq job_select (task-mboxes 2) job_running :t job_last :nil job_idx 0)
	(while job_running
		(mail-timeout (second job_select) timeout 0)
		(defq job_msg (mail-read (elem-get job_select (setq job_idx (mail-select job_select)))))
		(cond
			((or (= job_idx 1) (eql job_msg "")) (setq job_running :nil))
			((/= 0 (logand (getf job_msg +job_key) +job_hello))
				(setq job_last (setf-> job_msg (+job_key (logxor (getf job_msg +job_key) +job_hello)))))
			(:t (mail-timeout (second job_select) 0 0)
				(setq job_last job_msg)
				(fn_work job_msg (first job_select)))))
	(and job_last (= job_idx 1)
		(mail-send (getf job_last +job_reply)
			(setf-> (str-alloc +job_reply_size)
				(+job_reply_key (logior (getf job_last +job_key) +job_going))))))

;module
(env-push)

;these are called by the farm, from inside a method of the jobs object,
;so this is the jobs object

(defun desktop? (node)
	; (desktop? node) -> :t | :nil
	;a node of this machine that shows a desktop, by its @Gui; one of
	;another machine's is not seen, its services are its own
	(some (# (eql (cat "" (task-nodeid (mail-entry-id %0))) (cat "" node))) (mail-enquire "@Gui,")))

(defun off-desktops (nodes)
	; (off-desktops nodes) -> nodes
	;the nodes but those that show a desktop, all of them if every one does
	(defq clear (filter (# (not (desktop? %0))) nodes))
	(if (nempty? clear) clear nodes))

(defun create (key val nodes)
	;a child is started, the word that it has comes to the task mailbox.
	;If the children are to be away from this node, and there is another,
	;it is on one of the others, each in turn, and off the nodes named too
	;if there are others still; if they are to be here, it is on this one;
	;if off the desktops, where the farm puts it, but on a node that shows
	;none, nor this one if another is clear: a herd's node, (Local), that
	;is, the next of this machine's that is not
	(defq mode +kn_call_run away (get :away this))
	(when (eql away :here)
		(setq mode +kn_call_pin nodes (list (task-nodeid))))
	(when (eql away :gui)
		;pinned, a task only run may be moved on to a desktop's node; and
		;off this node too, its farm's and what else it runs, if another is
		;clear
		(setq mode +kn_call_pin nodes (off-desktops nodes))
		(when (some (# (or (desktop? %0) (eql (cat "" %0) (cat "" (task-nodeid))))) nodes)
			(defq clear (off-desktops (lisp-nodes :t)) others (filter (# (nql (cat "" %0) (cat "" (task-nodeid)))) clear))
			(if (nempty? others) (setq clear others))
			(setq nodes (list (elem-get clear (% key (length clear)))))))
	(when (or (eql away :t) (list? away))
		(defq me (task-nodeid)
			others (filter (# (nql %0 me)) (lisp-nodes :t))
			clear (if (list? away) (filter (# (not (find %0 away))) others) others))
		(if (nempty? clear) (setq others clear))
		;it is pinned there, a task that is only run on a node may be
		;moved on by the kernel, to this one as likely as not
		(if (nempty? others)
			(setq mode +kn_call_pin nodes (list (elem-get others (% key (length others)))))))
	(open-task (get :path this) (elem-get nodes (random (length nodes)))
		mode key (get :task_mbox this)))

(defun destroy (key val)
	;a child is told to go, the job it had goes back on the queue
	(when (defq child (get :child val)) (mail-send child ""))
	(when (defq job (get :job val))
		(def this :given_again (inc (get :given_again this)))
		;and it is counted, a job that keeps coming back is one no
		;child can do
		(defq tried (get :tried this) body (slice job +job_size -1)
			n (inc (ifn (. tried :find body) 0)))
		(. tried :insert body n)
		(def this :tries (max n (get :tries this)))
		(push (get :queue this) job)
		(undef val :job)))

(defun going (msg)
	;a child has said it has gone, :t if msg is that. The job it had is
	;put back on the queue, not counted as tried, and it is started again,
	;or let go of if there is no job waiting, (idle)
	(when (/= 0 (logand (getf msg +job_reply_key) +job_going))
		(defq key (logxor (getf msg +job_reply_key) +job_going) farm (get :farm this))
		(when (defq val (. farm :find key))
			(when (defq job (get :job val))
				(push (get :queue this) job)
				(undef val :job :timestamp))
			(if (empty? (get :queue this)) (. farm :let_go key) (. farm :restart key val)))
		:t))

(defun hello (key val)
	;a child told whose it is, with no job to do, so it can say it goes
	(mail-send (get :child val)
		(setf-> (str-alloc +job_size)
			(+job_key (logior key +job_hello))
			(+job_reply (get :reply_mbox this)))))

(defun idle ()
	;every child that is up and has no job is given one, and of those let
	;go of as many started as there are jobs for, but for those coming up
	(defq farm (get :farm this) coming 0)
	(. farm :each (lambda (key val)
			(cond
				((not (get :child val)) (++ coming))
				((not (get :job val)) (. this :give key val)))))
	(. farm :back (- (length (get :queue this)) coming)))

(defclass Jobs (path task_mbox reply_mbox &optional size away) :nil
	; (Jobs path task_mbox reply_mbox [size away]) -> jobs
	;children of the task at path, a node's worth of them if no size is
	;given, on any of the nodes. A size that is a list, (herd_max
	;[herd_init herd_growth]), is a herd on the nodes of this machine,
	;those that share its file system, as (Local) has it. They are
	;started at once.
	;
	;With away the children are kept off this node, if this machine has
	;another. A child whose job is one long call of native code, with no
	;task switch in it, holds up everything else on its node while it
	;runs, and on the node of the app that is the app itself, its mail to
	;the other children and from them, and the GUI if it is there.
	;
	;With an away that is a list of nodes they are kept off those too, if
	;this machine has others still: a child that works flat out, kept off
	;the node of another child that must be quick, the Motion demo's scout.
	;
	;With an away of :here they are kept on this node, and no other: a
	;child that has the GPU do its work, and draws where the GUI of this
	;node shows it, lib/gpu/tris.inc.
	;
	;With an away of :gui they are on the nodes but those of this machine
	;that show a desktop, and this one, if there are others, each in turn:
	;of the mesh, or of this machine for a herd: work that runs flat out for
	;long, a training, kept from the node a user is at, so its apps keep
	;their pace, and from the farm's own, its mail and what else it runs.
	(def this :path path :task_mbox task_mbox :reply_mbox reply_mbox
		:queue (list) :out 0 :tried (Fmap) :tries 0 :away away
		;the jobs given out again
		:given_again 0)
	(def this :farm (if (list? size)
			(apply (const Local) (cat (list (const create) (const destroy)) size))
			(Farm (const create) (const destroy) (ifn size (max 1 (length (lisp-nodes)))))))

	(defmethod :give (key val)
		; (. jobs :give key val) -> jobs
		;the next job on the queue to that child, if there is one
		(cond
			((defq job (pop (get :queue this)))
				;given longer for each time this job has come back, the farm
				;doubles the timeout of each (:refresh) that many times
				(def val :job job :timestamp (pii-time)
					:returns (if (= (get :tries this) 0) 0
						(ifn (. (get :tried this) :find (slice job +job_size -1)) 0)))
				;a copy is sent: a str mailed on the one node is the str itself,
				;and is the child's from then on. The job is kept to be given
				;again, and the key written into it for the next child would be
				;read by one still at work on it, its answer taken as another's
				(mail-send (get :child val)
					(setf-> (cat job)
						(+job_key key)
						(+job_reply (get :reply_mbox this)))))
			(:t (undef val :job :timestamp)))
		this)

	(defmethod :add (jobs)
		; (. jobs :add jobs) -> jobs
		;more jobs for the queue, the last of them is the first to go
		(def this :out (+ (get :out this) (length jobs)))
		(each (# (push (get :queue this) %0)) jobs)
		(idle)
		this)

	(defmethod :order (fnc)
		; (. jobs :order fnc) -> jobs
		;the jobs not yet given to a child put in order, (fnc job) -> num of
		;each, the least the first to go: for work whose worth changes as it
		;waits, the chunks of a world nearest where the eye is now. However
		;many are asked for at once, a child that comes free takes the one
		;most wanted then
		(when (> (length (defq queue (get :queue this))) 1)
			(def this :queue (map (const second)
				(sort (map (# (list (fnc %0) %0)) queue) (# (if (> (first %0) (first %1)) -1 1))))))
		this)

	(defmethod :out ()
		; (. jobs :out) -> num
		;how many jobs are not yet answered
		(get :out this))

	(defmethod :launched (msg)
		; (. jobs :launched msg) -> jobs
		;a child has started, msg is what came to the task mailbox
		;one that was not started has no id to send a job to. The farm
		;leaves the node that could not, and asks for the child of another
		(when (defq val (. (get :farm this) :reply msg))
			(def val :child (getf msg +kn_msg_reply_id))
			(. this :give (defq key (getf msg +kn_msg_key)) val)
			;none for it yet, it is told whose it is, so it can say it goes
			(unless (get :job val) (hello key val)))
		this)

	(defmethod :answered (msg)
		; (. jobs :answered msg) -> :nil | num
		;a job is done, msg is what came to the reply mailbox. How many
		;are still not answered is the result. :nil if the answer is
		;from a child that has since been started again, its job went
		;back on the queue and the answer is to be left alone.
		(defq key (getf msg +job_reply_key))
		(when (and (not (going msg)) (defq val (. (get :farm this) :find key)) (get :job val))
			(def this :out (dec (get :out this)))
			(. this :give key val)
			(get :out this)))

	(defmethod :job (msg)
		; (. jobs :job msg) -> :nil | job
		;the job an answer is to, msg is what came to the reply mailbox,
		;asked before it is passed to (:answered). :nil if the answer
		;is from a child that has since been started again, or is a child
		;saying it has gone, and then what it had is put back on the queue
		(and (not (going msg)) (defq val (. (get :farm this) :find (getf msg +job_reply_key)))
			(get :job val)))

	(defmethod :failed (msg)
		; (. jobs :failed msg) -> :nil | num
		;as (:answered), for a job that went wrong. It is not put back
		;on the queue, and its child is started again.
		(defq key (getf msg +job_reply_key) farm (get :farm this))
		(when (and (defq val (. farm :find key)) (get :job val))
			(def this :out (dec (get :out this)))
			(undef val :job :timestamp)
			(. farm :restart key val)
			(get :out this)))

	(defmethod :reply_to (reply_mbox)
		; (. jobs :reply_to reply_mbox) -> jobs
		;answers are to come to another mailbox from now on. The queue is
		;emptied, and the jobs that are out are forgotten, each child is
		;as one with nothing to do. Their answers go to the old mailbox,
		;and when that has been let go of they go nowhere: nothing that is
		;late can come in, and nothing has to be looked at to see if it is
		(. (get :farm this) :each (lambda (key val) (undef val :job :timestamp)))
		(def this :reply_mbox reply_mbox :queue (list) :out 0 :tried (Fmap) :tries 0)
		;and each that is up told where to say it goes
		(. (get :farm this) :each (lambda (key val) (if (get :child val) (hello key val))))
		this)

	(defmethod :clear ()
		; (. jobs :clear) -> jobs
		;the queue is emptied, the jobs the children have now are left
		;to finish and are all that is out
		(defq n 0)
		(. (get :farm this) :each (lambda (key val) (if (get :job val) (setq n (inc n)))))
		(def this :queue (list) :out n :tried (Fmap) :tries 0)
		this)

	(defmethod :cannot (msg)
		; (. jobs :cannot msg) -> jobs
		;a child can not do this work where it is, msg its answer. Its job
		;goes back on the queue, not counted as tried, its node is not asked
		;again while this farm lasts, and it is started again on another.
		;Only the fast path: without this word (:refresh) does the same for
		;the job and the child when its time is up
		(defq farm (get :farm this))
		(when (defq val (. farm :find (getf msg +job_reply_key)))
			(if (defq child (get :child val)) (. farm :refuse (task-nodeid child)))
			(when (defq job (get :job val))
				(push (get :queue this) job)
				(undef val :job :timestamp))
			(. farm :restart (getf msg +job_reply_key) val))
		this)

	(defmethod :restart ()
		; (. jobs :restart) -> jobs
		;every child is started again, and the queue is emptied. A child
		;with nothing to do for a while has gone, and one part way
		;through a job that is no longer wanted is told to stop.
		(defq farm (get :farm this) keys (list) vals (list))
		(. farm :each (# (undef %1 :job) (push keys %0) (push vals %1)))
		(each (# (. farm :restart %0 %1)) keys vals)
		(def this :queue (list) :out 0 :tried (Fmap) :tries 0)
		this)

	(defmethod :refresh (&optional timeout)
		; (. jobs :refresh [timeout]) -> :t | :nil
		;start again any child that has gone, or has had its job for
		;longer than its patience: the timeout is the patience to start
		;with, and it slides from there, see the top of this file
		(. (get :farm this) :refresh timeout))

	(defmethod :again ()
		; (. jobs :again) -> (given_again up_misses)
		;how much this farm has had to do again: the jobs given out again,
		;and the children started again before they were up. Each is a
		;patience to start with that was too short for this machine
		(list (get :given_again this) (get :up_misses (get :farm this))))

	(defmethod :heard (job)
		; (. jobs :heard job) -> jobs
		;the child that has this job has been heard from: its time
		;starts again, so it is started again only when it has said
		;nothing for the timeout, not when it is slow
		(. (get :farm this) :each (lambda (key val)
				(and (defq out (get :job val)) (eql (slice out +job_size -1) job)
					(def val :timestamp (pii-time)))))
		this)

	(defmethod :tries ()
		; (. jobs :tries) -> num
		;the most times any one job has been put back on the queue, its
		;child gone or too long over it. A job that no child can do, or
		;a child that can not start, shows as this going up and up.
		(get :tries this))

	(defmethod :size ()
		; (. jobs :size) -> num
		;how many children there are, those gone for want of work and not
		;started again yet among them: how many its work is for
		(defq n (get :gone (get :farm this)))
		(. (get :farm this) :each (lambda (key val) (setq n (inc n))))
		n)

	(defmethod :close ()
		; (. jobs :close) -> jobs
		;every child is told to go
		(. (get :farm this) :close)
		(def this :queue (list) :out 0 :tried (Fmap) :tries 0)
		this))

(defclass Monitored (path task_mbox reply_mbox told &optional size away) (Jobs path task_mbox reply_mbox size away)
	; (Monitored path task_mbox reply_mbox told [size away]) -> jobs
	;jobs that say how they go as they go. told is called with the app's
	;own part of a job, what follows its +job: (told :start job) as it is
	;given to a child, again if it is given again, its child gone or too
	;long over it, and (told :done job answer) as its answer comes, the
	;app's own part of that too, what follows its +job_reply
	(def this :told told)

	(defmethod :give (key val)
		; (. jobs :give key val) -> jobs
		(.super this :give key val)
		(if (defq job (get :job val)) ((get :told this) :start (slice job +job_size -1)))
		this)

	(defmethod :answered (msg)
		; (. jobs :answered msg) -> :nil | num
		(if (defq job (. this :job msg))
			((get :told this) :done (slice job +job_size -1) (slice msg +job_reply_size -1)))
		(.super this :answered msg)))

(defun jobs-farm (path units size retry_timeout on_reply &optional on_tries told away)
	; (jobs-farm path units size retry_timeout on_reply [on_tries told away]) -> tries
	;a farm run to its end by a task with nothing else to do: (Jobs path
	;task_mbox reply_mbox size away), or (Monitored) with told, given the units.
	;Each answer is (on_reply msg jobs) -> :nil | num, what (:answered) or
	;(:failed) says, and at 0 the farm is done. Each second told hears
	;(told :tick), the jobs it gives back are heard from, :stop the farm
	;done at once, nothing more waited for, then a job not
	;answered in retry_timeout is given out again, (:refresh), and if that
	;was more than before (on_tries tries). Three times and the farm stops,
	;and so does a read that gives nothing, the task told to go
	(defq select (list (mail-mbox) (mail-mbox) (mail-mbox)) working :t tried 0
		jobs (if told (Monitored path (first select) (second select) told size away)
			(Jobs path (first select) (second select) size away)))
	(. jobs :add units)
	(mail-timeout (third select) 1000000 0)
	(while working
		(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
		(cond
			((not msg) (setq working :nil))
			((= idx 0) (. jobs :launched msg))
			((= idx 1) (if (eql 0 (on_reply msg jobs)) (setq working :nil)))
			(:t (mail-timeout (third select) 1000000 0)
				(when told
					(defq heard (told :tick))
					(cond
						((eql heard :stop) (setq working :nil))
						((list? heard) (each (# (. jobs :heard %0)) heard))))
				(. jobs :refresh retry_timeout)
				(when (> (defq tries (. jobs :tries)) tried)
					(setq tried tries)
					(if on_tries (on_tries tries))
					(if (>= tries 3) (setq working :nil))))))
	(. jobs :close)
	tried)

(defun jobs-end (jobs select task_idx reply_idx)
	; (jobs-end jobs select task_idx reply_idx) -> :nil
	;a farm let go of, as its work stops: every child is told to go, and
	;the two of select, the mailboxes an app reads, that the farm had are
	;new ones, so nothing late of it comes in. A farm lasts while its work
	;goes on. It is not kept over a pause, a child with nothing to do goes
	;of its own accord and there is no telling which have: the next work
	;makes a new farm, on the new mailboxes. :nil, for the name the farm
	;was kept in, and nothing is done if that had none
	(when jobs
		(. jobs :close)
		(elem-set select task_idx (mail-mbox))
		(elem-set select reply_idx (mail-mbox)))
	:nil)

;module
(export-classes '(Jobs Monitored))
(export-symbols '(jobs-farm jobs-end off-desktops desktop?))
(env-pop)
