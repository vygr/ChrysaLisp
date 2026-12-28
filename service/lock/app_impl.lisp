(import "./app.inc")

(enums +select 0
	(enum main timer))

(defq +check_rate +second +lock_default_lease (* 60 +second)
	;how long a node can be missing from the routes before it has died
	+lock_node_grace (* 5 +second))

(defun conflict? (key_path locks)
	(some (# (every (const eql) key_path (pfind %0 :path))) locks))

(defun node-died? (node nodes known)
	; (node-died? node nodes known) -> :t | :nil
	;a node has died if it was known and is no longer there. A node that
	;has never been seen has not died, it is just not routed to us yet, as
	;happens for the first few seconds after a network boots.
	;A known node that drops out of the routes is given time to come back.
	;The routes shift about while a network settles, and a node missed for
	;a moment would have its claims dropped, and its locks taken away.
	(cond
		((find node nodes)
			(if (defq idx (some (# (if (eql (first %0) node) (!))) lock_gone))
				(setq lock_gone (erase lock_gone idx (inc idx))))
			:nil)
		((not (find node known)) :nil)
		((defq rec (some (# (if (eql (first %0) node) %0)) lock_gone))
			(> (- now (second rec)) +lock_node_grace))
		(:t (push lock_gone (list node now))
			:nil)))

(defun lock-drop (locks idx)
	;one out of a list of locks, the last put in its place
	(elem-set locks idx (last locks))
	(pop locks))

(defun lock-find (locks field val)
	; (lock-find locks field val) -> :nil | idx
	(some (# (if (eql (pfind %0 field) val) (!))) locks))

(defun purge-expired (writes reads nodes known now)
	(defq changed :nil i 0)
	; 1. purge writes if node died or lease expired
	(while (< i (length writes))
		(defq rec (elem-get writes i) node (pfind rec :node))
		(ifn (or (node-died? node nodes known)
				(> (- now (pfind rec :time)) +lock_default_lease))
			(++ i)
			(lock-drop writes i)
			(setq changed :t)))
	; 2. purge reads if lease expired
	(setq i 0)
	(while (< i (length reads))
		(defq rec (elem-get reads i))
		(ifn (> (- now (pfind rec :time)) +lock_default_lease)
			(++ i)
			(lock-drop reads i)
			(setq changed :t)))
	changed)

(defun log-lock-history (history action key mode)
	;the list is trimmed in place, as the caller holds it, and only once it
	;is twice the size, so the trim is not done on every lock
	(push history (cat key " (" action " " mode ")"))
	(when (>= (length history) (const (* 2 +lock_max_history)))
		(defq keep (slice history (const (neg (inc +lock_max_history))) -1))
		(clear history)
		(each (# (push history %0)) keep)))

(defun merge-locks (writes reads pending nodes known now history granted)
	(defq blocked (list) new_pending (list))
	(each (lambda (req)
			(defq node (pfind req :node))
			; drop request if caller node died, or it is long past its timeout.
			; A caller that gives up cancels its request, so this is only for
			; one that could not, and waits twice as long so the cancel comes first.
			(unless (or (node-died? node nodes known)
					(> (- now (pfind req :time)) (* 2 (pfind req :timeout))))
				(defq key (pfind req :key) key_path (pfind req :path) mode (pfind req :mode))
				(cond
					((= mode +lock_mode_write)
						(ifn (or (conflict? key_path writes)
								(conflict? key_path reads)
								(conflict? key_path blocked))
							(progn
								(pinsert req :time now)
								(push writes req)
								(push granted (list (pfind req :reply) now))
								(log-lock-history history "lock" key "write")
								(mail-send (pfind req :reply) ""))
							(push blocked req)
							(push new_pending req)))
					(:t ; +lock_mode_read
						(ifn (or (conflict? key_path writes) (conflict? key_path blocked))
							(progn
								(if (defq rec (some (# (if (eql (pfind %0 :key) key) %0)) reads))
									(pinsert rec :mode (inc (pfind rec :mode)) :time now)
									(push reads (pmap :key key :path key_path :mode 1 :time now)))
								(push granted (list (pfind req :reply) now))
								(log-lock-history history "lock" key "read")
								(mail-send (pfind req :reply) ""))
							(push blocked req)
							(push new_pending req)))))) pending)
	new_pending)

(defun locks-grant ()
	;what waits and can now be had, granted
	(defq nodes (lisp-nodes))
	(setq lock_pending (merge-locks lock_writes lock_reads lock_pending nodes
			(merge lock_known nodes) (pii-time) lock_history lock_granted)))

(defun unlock-write (key idx)
	(lock-drop lock_writes idx)
	(log-lock-history lock_history "unlock" key "write"))

(defun unlock-read (key)
	;one reader of a key less, and the lock gone with its last
	(when (defq idx (lock-find lock_reads :key key))
		(defq rec (elem-get lock_reads idx) cnt (dec (pfind rec :mode)))
		(if (> cnt 0) (pinsert rec :mode cnt) (lock-drop lock_reads idx))
		(log-lock-history lock_history "unlock" key "read")))

(defun main ()
	(defq select (task-mboxes +select_size) lock_service (mail-declare (task-mbox) "@Lock" "Lock Service 0.4")
		lock_writes (list) lock_reads (list) lock_pending (list) lock_history (list)
		;every node we have ever been routed to
		lock_known (list)
		;nodes missing from the routes, and since when
		lock_gone (list)
		;the claims granted, and the cancels of claims not yet come, each
		;(reply time): mail has no order over more than one route, and a
		;cancel can come before its claim. That claim is dropped as it
		;comes, it would be granted to nobody. Both are kept a lease
		lock_granted (list) lock_cancelled (list))
	(mail-timeout (elem-get select +select_timer) +check_rate 0)
	(while :t
		(let* ((idx (mail-select select)) (msg (mail-read (elem-get select idx))))
			(case idx
				(+select_main
					(bind '(reply_id type mode timeout) (getf-> msg +lock_rpc_reply_id +lock_rpc_type +lock_rpc_mode +lock_rpc_timeout))
					(defq key (slice msg +lock_rpc_size -1) key_path (split key "/"))
					(case type
						(+lock_type_claim
							(cond
								((defq idx (some (# (if (eql (first %0) reply_id) (!))) lock_cancelled))
									;its caller gave up before it came
									(setq lock_cancelled (erase lock_cancelled idx (inc idx))))
								(:t (defq caller_node (task-nodeid reply_id))
									(push lock_pending (pmap :key key :path key_path :mode mode :reply reply_id
											:node caller_node :time (pii-time) :timeout timeout))
									(locks-grant))))
						(+lock_type_release
							(if (defq idx (lock-find lock_writes :key key)) (unlock-write key idx) (unlock-read key))
							(mail-send reply_id "")
							(locks-grant))
						(+lock_type_cancel
							;the caller gave up waiting for a claim
							(cond
								((defq idx (lock-find lock_pending :reply reply_id))
									;still waiting, forget it
									(setq lock_pending (erase lock_pending idx (inc idx))))
								((not (defq idx (some (# (if (eql (first %0) reply_id) (!))) lock_granted)))
									;not come yet, it is dropped when it does
									(push lock_cancelled (list reply_id (pii-time))))
								;granted as the caller gave up, undo that
								(:t (setq lock_granted (erase lock_granted idx (inc idx)))
									(cond
										((/= mode +lock_mode_write) (unlock-read key))
										((defq idx (lock-find lock_writes :reply reply_id)) (unlock-write key idx)))))
							(locks-grant))
						(+lock_type_history
							;the last +lock_max_history entries
							(mail-send reply_id (join (slice lock_history
										(max 0 (- (length lock_history) +lock_max_history)) -1) "\n")))))
				(+select_timer
					(mail-timeout (elem-get select +select_timer) +check_rate 0)
					(defq nodes (lisp-nodes) now (pii-time)
						purged (purge-expired lock_writes lock_reads nodes (merge lock_known nodes) now))
					;what is kept of claims and cancels for a lease, then let go
					(setq lock_granted (filter (# (< (- now (second %0)) +lock_default_lease)) lock_granted)
						lock_cancelled (filter (# (< (- now (second %0)) +lock_default_lease)) lock_cancelled))
					(when (or purged (nempty? lock_pending))
						(locks-grant)))))))
