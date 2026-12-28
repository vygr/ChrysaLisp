(include "class/array/class.inc")
(include "class/hset/class.inc")
(include "./class.inc")

(defun mail-node-create ()
	;emit the code to make the entry of a node in the node map, its slots
	;in the order sys/mail/class.inc has them, up to the hops: the array
	;to slot_tuple of the caller's frame, its set of services to slot_set
	(call :array :create :nil '((:rsp slot_tuple)))
	(call :hset :create '(1) '((:rsp slot_set)))
	;the set and the time
	(call :array :push_back2 '((:rsp slot_tuple) (:rsp slot_set) 0))
	;the sessions, of the cluster and the system
	(call :array :push_back2 '((:rsp slot_tuple) +node_unheard +node_unheard))
	;the id of its machine
	(call :array :push_back2 '((:rsp slot_tuple) 0 0))
	(call :array :push_back '((:rsp slot_tuple) +node_unheard)))
