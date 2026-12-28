;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; keepers, a few children that each keep what they are given
;
; A farm of jobs, ./jobs.inc, gives any job to any child, and each job has
; all in it that it needs. Here each child has things of its own from one
; asking to the next, the bodies of some robots say, so what it is asked
; is small, and it is asked many times a second. The app asks them all at
; once, (:ask), and goes on with something else, the picture of what it
; had, say, and then takes all the answers, (:take), waiting for what is
; still to come, its own node free for its other tasks as it does.
;
; What a child keeps is never the only one there is: the app has the truth
; of it. An answer that does not come in time is :nil, and the app does that
; work itself, and a child that has gone, or is late again and again, is
; started again, with another key, and has nothing. So there may be none at
; all, on a machine of one node, and all still goes on.
;
; They are on the other nodes of this machine, one with a desktop last. A
; child that has not been asked for a while goes of its own accord, and
; says so, and is started again as it is wanted, (:up).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./farm.inc")
(import "./jobs.inc")

;what a child is asked, and answers, the app's own after it. The first it is
;asked, +keeper_hello, is only if it is there, and one that goes says +keeper_going
(structure +keeper_ask 0
	(long seq key)
	(netid reply)
	(offset body))
(structure +keeper_told 0
	(long seq key)
	(offset body))
(defq +keeper_hello 0 +keeper_going -1)
;what is waited on, by a child for what it is asked and by the app for the answers:
;those, and a timer
(enums +keeper_select 0
	(enum mail timer))

(defun keeper-child (timeout fn_work)
	; (keeper-child timeout fn_work)
	;the loop of a child: each asking is given to (fn_work body) -> str, till it is
	;told to go, an empty message, or has been asked nothing for timeout us
	(defq select (task-mboxes +keeper_select_size) going :nil last_ask :nil)
	(while (not going)
		(mail-timeout (elem-get select +keeper_select_timer) timeout 0)
		(defq idx (mail-select select) msg (mail-read (elem-get select idx)))
		(defq told (lambda (seq body)
			(mail-send (getf last_ask +keeper_ask_reply) (cat (setf-> (str-alloc +keeper_told_size) (+keeper_told_seq seq) (+keeper_told_key (getf last_ask +keeper_ask_key))) body))))
		(cond
			((= idx +keeper_select_timer) (setq going :t) (if last_ask (told +keeper_going "")))
			((< (length msg) +keeper_ask_size) (setq going :t))
			(:t (mail-timeout (elem-get select +keeper_select_timer) 0 0)
				(setq last_ask msg)
				(defq seq (getf msg +keeper_ask_seq))
				(told seq (if (= seq +keeper_hello) "" (fn_work (slice msg +keeper_ask_size -1))))))))

(defun blobs-pack (blobs &optional had to_str)
	; (blobs-pack blobs [had to_str]) -> str
	;some strs as one, for (blobs-unpack). had is a list as long, what was last sent of
	;each, or :nil: one that is still the same is not sent, and had is as it is now. Then
	;they may be other than strs, a floats say, each made one by (to_str blob) if it is to
	;be sent; one that is written to in its place is to be a copy
	(defq pack (lambda (blob) (cat (char (length blob) +int_size) blob)))
	(apply (const cat) (if had
		(map (lambda (blob was)
			(cond ((eql blob was) (const (char +max_int +int_size)))
				(:t (elem-set had (!) blob)
					(pack (if (str? blob) blob (to_str blob)))))) blobs had)
		(map pack blobs))))

(defun blobs-unpack (data at had)
	; (blobs-unpack data at had) -> num
	;what (blobs-pack) made at a place of a str, in had, as many as that is long, one
	;that was not sent as it was; and where that ends
	(each (lambda (&ignore)
			(defq many (code data +int_size at))
			(setq at (+ at +int_size))
			(when (/= many (const (code (char +max_int +int_size) +int_size 0)))
				(elem-set had (!) (slice data at (+ at many)))
				(setq at (+ at many)))) had)
	at)

;module
(env-push)

;how often it is looked for if a child has gone, how long one may take to come up,
;us, and how often one may be late before it is started again
(defq +tend_every +second +up_most (* 20 +second) +late_most 4)

;these are called by the farm, from inside a method of the keepers, so this is them

(defun create (key val nodes)
	(defq me (cat "" (task-nodeid)) others (filter (# (nql (cat "" %0) me)) (lisp-nodes :t)))
	(when (nempty? others)
		(setq others (off-desktops others))
		(open-task (get :path this) (elem-get others (% key (length others))) +kn_call_pin key (get :task_mbox this))))

(defun destroy (key val)
	(if (defq child (get :child val)) (mail-send child "")))

(defun ask (key val seq body)
	;the children are handed a str of their own
	(mail-send (get :child val) (cat (setf-> (str-alloc +keeper_ask_size) (+keeper_ask_seq seq) (+keeper_ask_key key) (+keeper_ask_reply (get :reply_mbox this))) body)))

(defun heard (msg)
	; (heard msg) -> :nil | (key seq body)
	;what a child said, :nil if it is one that is no more, or is going
	(defq key (getf msg +keeper_told_key) seq (getf msg +keeper_told_seq) farm (get :farm this) val (. farm :find key))
	(cond
		((not val) :nil)
		((= seq +keeper_going) (. farm :let_go key) :nil)
		(:t (def val :up :t)
			(undef val :timestamp)
			;one that only answers what it was asked before is late still
			(if (or (= seq +keeper_hello) (= seq (get :seq this))) (def val :late 0))
			(list key seq (slice msg +keeper_told_size -1)))))

(defclass Keepers (path many) :nil
	; (Keepers path many) -> keepers
	;so many children of the task at path, (keeper-child)
	(def this :path path :task_mbox (mail-mbox) :reply_mbox (mail-mbox) :time_mbox (mail-mbox) :seq +keeper_hello :asked (list) :tended (pii-time))
	(def this :farm (Farm (const create) (const destroy) many))

	(defmethod :up ()
		; (. keepers :up) -> (key ...)
		;those that are there to be asked now, by their keys; one started again has
		;another. It does not wait: those that have come up are told hello, and those
		;that have gone are started again
		(raise :farm :task_mbox :reply_mbox :tended)
		(while (mail-poll (list task_mbox))
			(when (defq msg (mail-read task_mbox) val (. farm :reply msg))
				;it may have gone since, if this was not called for a while, and is
				;started again if it does not say it is there
				(def val :child (getf msg +kn_msg_reply_id) :timestamp (pii-time))
				(ask (getf msg +kn_msg_key) val +keeper_hello "")))
		(while (mail-poll (list reply_mbox)) (heard (mail-read reply_mbox)))
		(when (> (- (defq now (pii-time)) tended) +tend_every)
			(def this :tended now)
			(. farm :back (get :gone farm))
			(. farm :refresh +up_most))
		(defq out (list))
		(. farm :each (# (if (get :up %1) (push out %0))))
		(sort out (const -)))

	(defmethod :ask (keys bodies)
		; (. keepers :ask keys bodies) -> keepers
		;each of those, (:up), asked its own
		(raise :farm)
		(def this :seq (defq seq (inc (get :seq this))) :asked keys)
		(each (# (if (defq val (. farm :find %0)) (ask %0 val seq %1))) keys bodies)
		this)

	(defmethod :take (patience)
		; (. keepers :take patience) -> (:nil | str ...)
		;what each that was asked last answers, :nil for one that has not in patience us
		;from now
		(raise :farm :reply_mbox :time_mbox :seq (keys (get :asked this)))
		(defq out (map (const (lambda (&ignore) :nil)) keys) left (length keys) select (list reply_mbox time_mbox))
		(while (mail-poll (list time_mbox)) (mail-read time_mbox))
		(mail-timeout time_mbox patience 0)
		(while (> left 0)
			(defq idx (mail-select select) msg (mail-read (elem-get select idx)))
			(cond
				((= idx +keeper_select_timer) (setq left 0))
				((and (defq said (heard msg)) (= (second said) seq) (defq at (find (first said) keys)))
					(elem-set out at (third said))
					(-- left))))
		(mail-timeout time_mbox 0 0)
		(each (lambda (key body)
				(when (and (not body) (defq val (. farm :find key)))
					(def val :late (inc (get :late val)))
					(if (> (get :late val) +late_most) (. farm :restart key val)))) keys out)
		out)

	(defmethod :close ()
		; (. keepers :close) -> keepers
		;all of them told to go
		(. (get :farm this) :close)
		this)
)

;module
(export-classes '(Keepers))
(env-pop)
