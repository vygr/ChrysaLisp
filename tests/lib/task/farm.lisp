(report-header "Farm: children let go of and made again, as the app asks; those of nodes that refuse, and times, are in lib/task/global")
(import "lib/task/farm.inc")

;no task is started: what the farm would have started, and stopped, is kept
(defq ff_made (list) ff_gone (list))
(defun ff-create (key val nodes) (def val :name (cat "child " (str key))) (push ff_made key))
(defun ff-destroy (key val) (push ff_gone key))
(defun ff-did ()
	; (ff-did) -> (made gone)
	;since it was last asked
	(defq out (list ff_made ff_gone))
	(setq ff_made (list) ff_gone (list))
	out)
(defun ff-reply (key id)
	; (ff-reply key id) -> msg
	(setf-> (str-alloc +kn_msg_reply_size) (+kn_msg_key key) (+kn_msg_reply_id id) (+kn_msg_reply_node (task-nodeid))))

(defq ff (Farm ff-create ff-destroy 5))
(assert-list-eq "as many as it is told, each a key of its own" '((0 1 2 3 4) ()) (ff-did))
(assert-list-eq "a refresh with nothing wrong does nothing, and says so" '(:nil (() ())) (list (. ff :refresh) (ff-did)))
(assert-eq "the word that one is started is of its entry" "child 3" (get :name (. ff :reply (ff-reply 3 (task-mbox)))))
(assert-eq "one that is no more has none" :nil (. ff :reply (ff-reply 99 (task-mbox))))
(. ff :restart 1 (. ff :find 1))
(assert-list-eq "one started again is another key" '((5) (1) :nil 5) (cat (ff-did) (list (. ff :find 1) (. ff :size))))

;gone of its own accord is not told to go
(.-> ff (:let_go 0) (:let_go 2) (:let_go 77))
(assert-list-eq "two let go of, one that was not there is not counted" '(3 2 (() ())) (list (. ff :size) (get :gone ff) (ff-did)))
(. ff :back 1)
(assert-list-eq "one back for the work there is" '(4 1 ((6) ())) (list (. ff :size) (get :gone ff) (ff-did)))
(. ff :back 9)
(assert-list-eq "no more than went" '(5 0 ((7) ())) (list (. ff :size) (get :gone ff) (ff-did)))

(. ff :refuse (task-nodeid)) (. ff :refuse (task-nodeid))
(assert-eq "a node refuses the once" 1 (length (. ff :refused)))
(assert-true "with none left to ask, this machine's are" (nempty? (. ff :nodes)))
(. ff :close)
(assert-list-eq "closed, each is told to go" '(0 5) (list (. ff :size) (length (second (ff-did)))))
