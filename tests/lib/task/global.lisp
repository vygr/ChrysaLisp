(report-header "System: global, a task on every node, and a node that can not start it")

(import "lib/task/global.inc")

;a node need not be one that runs what it is sent, docs/ai_digest/alien_nodes.md.
;Such a node answers an id of 0, as a node here does of a file it has not
;got, and that is what stands for it: the task asked for is not there
(defq gl_mbox (mail-mbox) gl_told (mail-mbox) gl_made (list) gl_gone (list)
	gl_task "tests/system/no_such_child_zyz.lisp")

(defun gl-create (key node)
	(push gl_made (cat key)))

(defun gl-destroy (key val)
	(push gl_gone (cat key)))

(defun gl-size (global)
	(defq num 0)
	(. global :each (lambda (key val) (++ num)))
	num)

(defun gl-replies (global num)
	;the answers to that many asked, how many of them were of a task started
	(defq started 0)
	(times num
		(if (. global :launched (mail-read gl_mbox)) (++ started)))
	started)

(defq gl (Global gl_task gl_mbox gl_told gl-create gl-destroy))
(. gl :refresh)
(defq gl_nodes (length gl_made))
(assert-true "a task is asked of every node there is" (and (> gl_nodes 0) (= gl_nodes (length (lisp-nodes)))))
(assert-eq "and each has an entry" gl_nodes (gl-size gl))
(assert-eq "none of them could start it" 0 (gl-replies gl gl_nodes))
(assert-eq "the entry of each that could not is destroyed" (str (sort (map (const hex-encode) gl_made))) (str (sort (map (const hex-encode) gl_gone))))
(assert-eq "none is left" 0 (gl-size gl))
(assert-eq "nor said to be" "0 nodes" (. gl :text))
(assert-eq "each is known to have refused" gl_nodes (length (. gl :refused)))
(setq gl_made (list))
(assert-true "the next look says it is not what it was" (. gl :refresh))
(assert-eq "and none of them is asked again" 0 (length gl_made))
(assert-true "and the one after says it is" (not (. gl :refresh)))
(. gl :refresh 0)
(assert-eq "nor when the time to wait has gone" 0 (length gl_made))
(. gl :close)

;a task that can be started: its entry is given back, to keep the id in
(setq gl_made (list) gl_gone (list) gl_task "(task-sleep 1)")
(defq gl (Global gl_task gl_mbox gl_told gl-create gl-destroy))
(. gl :refresh)
(assert-eq "one that every node can start is started on each" gl_nodes (gl-replies gl (length gl_made)))
(assert-eq "none refused" 0 (length (. gl :refused)))
(assert-eq "and every entry is kept" gl_nodes (gl-size gl))
(. gl :close)
(assert-eq "till it is closed" gl_nodes (length gl_gone))

;children that answer: each asked the once till it has, told to go at the end
(import "./././system/data/global_child.inc")
(setq gl_made (list) gl_gone (list) gl_task "tests/system/data/global_child.lisp")
(defun gl-asks (global num)
	; (gl-asks global num) -> (least most)
	;what that many answers say, how often each child has been asked
	(defq least +max_int most 0)
	(times num
		(. global :answered (defq msg (mail-read gl_told)))
		(setq least (min least (getf msg +gl_reply_asks)) most (max most (getf msg +gl_reply_asks))))
	(list least most))
(defq gl (Global gl_task gl_mbox gl_told gl-create gl-destroy))
(. gl :refresh)
;one started again may still answer, late, before the new one is up
(assert-true "a late answer is of its node" (. gl :answered (setf-> (str-alloc +gl_reply_size) (+node_told_node (first gl_made)))))
(. gl :ask)
(assert-true "none is asked before it is up" (not (mail-poll (list gl_told))))
(assert-eq "each node's child is up" gl_nodes (gl-replies gl gl_nodes))
(. gl :ask) (. gl :ask)
(assert-list-eq "asked twice over before it answers, each has the one" '(1 1) (gl-asks gl gl_nodes))
(task-sleep 50000)
(assert-true "and no more come" (not (mail-poll (list gl_told))))
(. gl :ask)
(assert-list-eq "and each is asked again once it has" '(2 2) (gl-asks gl gl_nodes))
;an answer of one that is there no more, as one started again has, is no word of the new
(defq gl_was (setf-> (str-alloc +gl_reply_size) (+node_told_node (str-alloc +node_id_size))))
(assert-eq "an answer of a node that is not there" :nil (. gl :answered gl_was))
(. gl :close)

;a farm, children on any node, leaves a node that could not start one too,
;while that farm lasts, and asks for the child of another at once. Chris:
;"they would ignore that node from then on. It's only for this specific
;instance, so not permenant."
(import "lib/task/farm.inc")

(defq fm_mbox (mail-mbox) fm_asked (list) fm_gone 0 fm_task "tests/system/no_such_child_zyz.lisp" fm_at 0)

(defun fm-create (key val nodes)
	;each node in turn, of those the farm gives: not one it has left
	(defq node (elem-get nodes (% (++ fm_at) (length nodes))))
	(push fm_asked (cat node))
	(open-task fm_task node +kn_call_pin key fm_mbox))

(defun fm-destroy (key val)
	(++ fm_gone))

(defun fm-replies (farm want)
	;the answers, till no more come: how many were of a child started. The
	;ones wanted are waited for, then a quiet second says there are no more
	(defq started 0 got 0)
	(while (and (< got want) (defq msg (mail-read fm_mbox)))
		(++ got)
		(if (. farm :reply msg) (++ started)))
	(while (defq msg (mail-read-timeout fm_mbox +second))
		(if (. farm :reply msg) (++ started)))
	started)

(defq fm (Farm fm-create fm-destroy 1))
(assert-eq "a farm of one child asks one node for it" 1 (length fm_asked))
(assert-eq "no node can start a child that is not there" 0 (fm-replies fm (length (lisp-nodes))))
(assert-eq "every node was asked, the once, each as the one before said no"
	(str (sort (map (const hex-encode) (lisp-nodes)))) (str (sort (map (const hex-encode) fm_asked))))
(assert-eq "and each is known to have refused" (length (lisp-nodes)) (length (. fm :refused)))
(assert-eq "the farm has its one child still, asked for and not there" 1 (. fm :size))
(defq fm_were (length fm_asked))
(. fm :refresh)
(assert-eq "it is not asked for again till its time is up" fm_were (length fm_asked))
(. fm :close)

;one that can be started: its entry is given back, and no node is left
(setq fm_asked (list) fm_task "(task-sleep 1)")
(defq fm (Farm fm-create fm-destroy 3))
(assert-eq "three children that can be started are" 3 (fm-replies fm 3))
(assert-eq "none refused" 0 (length (. fm :refused)))
(. fm :close)

;a task started again for its time being up makes the next of that node wait
;twice as long, so a slow node is never started again for ever. The entries'
;times are set here, a patience to start with of 1s: 1.5s is up the once, it
;is not up when the time is given twice, and 2.5s is up the twice
(setq gl_made (list) gl_gone (list) gl_task "(task-sleep 1)")
(defq gl (Global gl_task gl_mbox gl_told gl-create gl-destroy))
(. gl :refresh)
(gl-replies gl (length gl_made))
(defun gl-age (us)
	(defq now (pii-time))
	(. gl :each (lambda (key val) (def val :timestamp (- now us)))))
(gl-age 1500000) (setq gl_made (list))
(. gl :refresh 1000000)
(assert-eq "one whose time is up is started again" gl_nodes (length gl_made))
(gl-replies gl (length gl_made))
(gl-age 1500000) (setq gl_made (list))
(. gl :refresh 1000000)
(assert-eq "and the next is given twice the time" 0 (length gl_made))
(gl-age 2500000)
(. gl :refresh 1000000)
(assert-eq "and started again when that is up" gl_nodes (length gl_made))
(gl-replies gl (length gl_made))
(. gl :close)

;a farm the same: a child started again before it was up makes the next wait
;twice as long, and one started again when it was, for its time being up,
;makes the next that is up wait twice as long
(setq fm_asked (list) fm_task "(task-sleep 1)")
(defq fm (Farm fm-create fm-destroy 1))
(defun fm-age (us)
	(defq now (pii-time))
	(. fm :each (lambda (key val) (def val :timestamp (- now us)))))
(fm-age 1500000)
(. fm :refresh 1000000)
(assert-eq "a child not up whose time is up is started again, and counted" 1 (get :up_misses fm))
(fm-age 1500000)
(. fm :refresh 1000000)
(assert-eq "the next, not up, is given twice the time" 1 (get :up_misses fm))
;the answers taken, and the child said to be up, as a user of a farm says it
(fm-replies fm (length fm_asked))
(. fm :each (lambda (key val) (def val :child (task-mbox))))
(fm-age 1500000)
(. fm :refresh 1000000)
(assert-eq "one up is given the time to start with, and started again when it is up" 1 (get :late fm))
(fm-age 1500000)
(. fm :refresh 1000000)
(assert-eq "the next that is up is given twice the time" 1 (get :late fm))
(. fm :close)
