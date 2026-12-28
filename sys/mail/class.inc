(include "././list/class.inc")
(include "././heap/class.inc")

;;;;;;;;;;;;;;;;;;;
; mail static class
;;;;;;;;;;;;;;;;;;;

;a node's entry in the node map is an array, these are its slots. The time
;is when the node is purged, if not heard from before then. The
;system is the id of the machine the node is on, 0 till its ping is heard. The
;routes to the node, the node ids of the peers to send by, follow the hops.
(enums +node 0
	(enum set time session_cluster session_sys system1 system2 hops vias))
;a node with no way to it from here is kept till its time is up, with
;no vias and these hops, and is not listed, nor are its services. So what
;is held of its sessions is still there to set a late ping against. A
;ping by another way, of the session held, is a better route and it is
;back. One whose process is known to have gone holds this session, which
;no ping is newer than, a node id is never used again.
(defq +node_hops_none 0x7fffffff +node_session_gone 0x7fffffffffffffff
	;the sessions and the hops of a node no ping has been heard of yet, so
	;the first there is is newer
	+node_unheard -1)

(def-class :sys_mail :nil
	(dec-method :statics_init sys/mail/statics_init :static)
	(dec-method :statics_init1 sys/mail/statics_init1 :static)
	(dec-method :alloc_mbox sys/mail/alloc_mbox :static :nil (:r0 :r1))
	(dec-method :free_mbox sys/mail/free_mbox :static (:r0))
	(dec-method :validate sys/mail/validate :static (:r0) (:r0))
	(dec-method :alloc sys/mail/alloc :static (:r0) (:r0 :r1))
	(dec-method :free sys/mail/free :static (:r0))
	(dec-method :alloc_obj sys/mail/alloc_obj :static (:r0 :r1 :r2) (:r0))
	(dec-method :free_obj sys/mail/free_obj :static (:r0) (:r0 :r1 :r2))
	(dec-method :send sys/mail/send :static (:r0))
	(dec-method :read sys/mail/read :static (:r0) (:r0 :r1))
	(dec-method :poll sys/mail/poll :static (:r0) (:r0 :r4 :r5))
	(dec-method :select sys/mail/select :static (:r0) (:r0))
	(dec-method :mymail sys/mail/mymail :static :nil (:r0 :r1))
	(dec-method :service sys/mail/service :static (:r0 :r1 :r2) (:r0))
	(dec-method :ping sys/mail/ping :static (:r0))
	(dec-method :kick sys/mail/kick :static)
	(dec-method :declare sys/mail/declare :static (:r0 :r1 :r2) (:r0))
	(dec-method :forget sys/mail/forget :static (:r0))
	(dec-method :enquire sys/mail/enquire :static (:r0) (:r0))
	(dec-method :devices sys/mail/devices :static () (:r0))
	(dec-method :junk_mail sys/mail/junk_mail :static (:r3))
	(dec-method :in sys/mail/in :static (:r0 :r1 :r2 :r3))
	(dec-method :out sys/mail/out)
	(dec-method :ready sys/mail/ready :static (:r0 :r1 :r2) (:r0))
	(dec-method :lisp_validate sys/mail/lisp_validate :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_read sys/mail/lisp_read :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_poll sys/mail/lisp_poll :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_select sys/mail/lisp_select :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_send sys/mail/lisp_send :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_declare sys/mail/lisp_declare :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_enquire sys/mail/lisp_enquire :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_devices sys/mail/lisp_devices :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_netid sys/mail/lisp_netid :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_timeout sys/mail/lisp_timeout :static (:r0 :r1) (:r0 :r1)))

;must be power 2
;the ping backs off, from the min period to the max, till a kick starts it
;again. A kick is a ping from a node that saw a link come up or go down.
;Each node answers one at some time within the spread, which is the stagger
;for each node it knows of, and no less than the min stagger, so the rate
;of the answers does not grow with the network. A node not heard from in
;the spread plus the window is purged. A node is also purged if not heard
;from in twice the period its last ping gave, plus the slack. An emulated
;node runs some 10 times slower, so the window and the slack are longer.
;how many pings say a node has no @ services, after the last has gone
(defcvar 'ping_sys_tail 3)
(defcvar 'ping_period_min +second 'ping_period_max (* 64 +second) 'ping_tick 100000
	'ping_stagger 50000 'ping_stagger_min +second
	'ping_window (* 3 +second)
	'ping_slack (* 2 +second) 'ping_stall +second)
;how late a node is in running a task that is ready counts as load, one
;more task for each this many us. See sys/statics/class.inc.
(defcvar 'lag_per_task 32000)
(defcvar 'num_mbox_buckets 8)
;the lists of mail in the statics, end to end: the timeout, outbound and
;parcel lists, and then the buckets, sys/statics/class.inc
(defcvar 'num_mail_lists (+ num_mbox_buckets 3))

;useful helpers for net_id and node_id

(defun load-node-id (src so &optional t1 t2)
	(setd t1 :r3 t2 :r4)
	(load-fields src (list (+ so +node_id_node1) (+ so +node_id_node2)) (list t1 t2)))

(defun save-node-id (dst do &optional t1 t2)
	(setd t1 :r3 t2 :r4)
	(save-fields dst (list (+ do +node_id_node1) (+ do +node_id_node2)) (list t1 t2)))

(defun assign-node-id (src so dst do &optional t1 t2)
	(load-node-id src so t1 t2)
	(save-node-id dst do t1 t2))

(defun load-net-id (src so &optional t1 t2 t3)
	(setd t1 :r2 t2 :r3 t3 :r4)
	(load-fields src
		(list (+ so +net_id_mbox_id) (+ so +net_id_node_id +node_id_node1) (+ so +net_id_node_id +node_id_node2))
		(list t1 t2 t3)))

(defun save-net-id (dst do &optional t1 t2 t3)
	(setd t1 :r2 t2 :r3 t3 :r4)
	(save-fields dst
		(list (+ do +net_id_mbox_id) (+ do +net_id_node_id +node_id_node1) (+ do +net_id_node_id +node_id_node2))
		(list t1 t2 t3)))

(defun assign-net-id (src so dst do &optional t1 t2 t3)
	(load-net-id src so t1 t2 t3)
	(save-net-id dst do t1 t2 t3))
