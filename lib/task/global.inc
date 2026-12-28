;;;;;;;;;;;;;;;;;;;;
; global task object
;;;;;;;;;;;;;;;;;;;;

(import "./child.inc")

;module
(env-push)

;these are called by the methods of a global, so this is that, and e is
;where the app called it from

(defun begin (key now e)
	;the child of a node asked for, and the entry of it made
	(def (defq node (env 1)) :timestamp now)
	(open-task (get :task this) key +kn_call_pin 0 (get :task_mbox this))
	(if (defq create (get :create this)) (callback create e key node))
	;must (cat key) to convert to pure string key !
	(. this :insert (cat key) node))

(defun finish (key node e)
	;the child of a node told to go
	(if (defq child (get :child node)) (mail-send child ""))
	(if (defq destroy (get :destroy this)) (callback destroy e key node)))

(defclass Global (task task_mbox reply_mbox &optional create destroy) (Fmap)
	; (Global task task_mbox reply_mbox [create destroy]) -> global
	;a child on every node there is, of the task, a file or what
	;(source-task) gives, whose loop is (node-child). The app passes what
	;comes to the two mailboxes on, to (:launched) and (:answered), calls
	;(:refresh) now and then, and (:ask) as often as it would hear.
	;
	;The entry of a node is an env, for the app to keep its own things of
	;that node in: (create key node) is called as it is made, and
	;(destroy key node) as it goes. :child is the child's id, once it is
	;up, and :timestamp when it was last heard of.
	;
	;the nodes that were asked for a task and could not start it. They are
	;not asked again: a node need not be one that runs what it is sent, see
	;docs/ai_digest/alien_nodes.md
	;and how many times the task of each node has been started again for
	;its time being up: each doubles how long the next is given, so a slow
	;node is given the time it needs, never started again for ever
	(def this :task task :task_mbox task_mbox :reply_mbox reply_mbox
		:create create :destroy destroy :refused (list) :timed_out (Fmap) :mutated :nil)

	(defmethod :refresh (&optional timeout)
		; (. global :refresh [timeout]) -> :t | :nil
		;scan known nodes and update node map, :t if it is not what it was at
		;the last of these
		;merge local node to bypass eventual consistency UI lag. The
		;timeout is the patience to start with, doubled for each time the
		;task of that node has been started again for its time being up
		(defq refused (get :refused this)
			network_nodes (filter (# (not (find %0 refused))) (lisp-nodes))
			old_keys (list) old_vals (list)
			mutated (get :mutated this) now (pii-time) e (penv) timed_out (get :timed_out this))
		(. this :each (lambda (key val) (push old_keys key) (push old_vals val)))
		;test for vanished and timeout nodes
		(each (lambda (key val)
				(cond
					((find key network_nodes)
						;found, so check timestamp
						(and timeout
							(defq then (get :timestamp val))
							(> (- now then) (* timeout (<< 1 (min (defq n (ifn (. timed_out :find key) 0)) 20))))
							(progn
								(setq mutated :t)
								(. timed_out :insert key (inc n))
								(finish key val e)
								(begin key now e))))
					(:t ;not found
						(setq mutated :t)
						(finish key val e)
						(. this :erase key)))) old_keys old_vals)
		;test for new nodes
		(each (lambda (key)
				(unless (find key old_keys)
					(setq mutated :t)
					(begin key now e))) network_nodes)
		(def this :mutated :nil)
		mutated)

	(defmethod :launched (msg)
		; (. global :launched msg) -> :nil | node
		;what a kernel answers when it is asked to start the task of a
		;node. If it did, the entry of that node, its child now one to be
		;asked. If it could not, the id is 0, the entry is destroyed, and
		;that node is not asked again
		(defq child (getf msg +kn_msg_reply_id))
		(cond
			((task-started? child)
				(when (defq node (. this :find (slice child +mailbox_id_size -1)))
					(def node :child child :timestamp (pii-time) :ready :t)
					node))
			((>= (length msg) +kn_msg_reply_size)
				;the answer says who could not, an id of 0 does not
				(defq key (getf msg +kn_msg_reply_node) refused (get :refused this) e (penv))
				(unless (find key refused) (push refused (cat key)))
				(when (defq node (. this :find key))
					(finish key node e)
					(. this :erase key)
					(def this :mutated :t))
				:nil)))

	(defmethod :answered (msg)
		; (. global :answered msg) -> :nil | node
		;what a child has said, a +node_told and the app's own. The entry of
		;its node, :nil if that has gone, and it may be asked again
		(when (defq node (. this :find (getf msg +node_told_node)))
			(def node :timestamp (pii-time) :ready :t)
			node))

	(defmethod :ask ()
		; (. global :ask) -> global
		;every child that is up, and has answered the last it was asked, is
		;asked again
		(defq reply_mbox (get :reply_mbox this))
		(. this :each (lambda (key node)
				(when (and (get :ready node) (defq child (get :child node)))
					(def node :ready :nil)
					(mail-send child reply_mbox))))
		this)

	(defmethod :text ()
		; (. global :text) -> str
		;how many nodes it is on, to be read
		(cat (str (defq num (. this :size))) (if (= num 1) " node" " nodes")))

	(defmethod :refused ()
		; (. global :refused) -> nodes
		;the nodes that could not start the task
		(get :refused this))

	(defmethod :close ()
		; (. global :close) -> global
		;close tasks
		(defq e (penv))
		(.-> this (:each (lambda (key val) (finish key val e))) :empty)))

;module
(export-classes '(Global))
(env-pop)
