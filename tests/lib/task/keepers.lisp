(report-header "Keepers: strs sent once and kept, and children that are asked and answer")

(import "lib/task/keepers.inc")

;strs as one, and back
(defq kp_blobs (list "one" "" "three") kp_out (list :nil :nil :nil) kp_pack (blobs-pack kp_blobs))
(assert-eq "it ends where the last of them does" (+ (length kp_pack) 2) (blobs-unpack (cat "ab" kp_pack) 2 kp_out))
(assert-list-eq "they are as they were" kp_blobs kp_out)
;kept by both ends
(defq kp_here (list :nil :nil :nil) kp_there (list :nil :nil :nil))
(blobs-unpack (blobs-pack kp_blobs kp_here) 0 kp_there)
(assert-list-eq "all of them the first time" kp_blobs kp_there)
(defq kp_pack (blobs-pack (list "one" "" "four") kp_here))
(assert-eq "only what is new after that" (+ (* 3 +int_size) 4) (length kp_pack))
(blobs-unpack kp_pack 0 kp_there)
(assert-list-eq "and the other end has them all" (list "one" "" "four") kp_there)
;one that is not a str is made one if it is sent, and not if it is as it was
(defq kp_made 0 kp_str (lambda (nums) (++ kp_made) (str nums)) kp_here (list :nil))
(blobs-pack (list (nums 1 2)) kp_here kp_str)
(blobs-pack (list (nums 1 2)) kp_here kp_str)
(assert-eq "what is as it was is not made a str again" 1 kp_made)

;children, on a machine of more than one node, and none on one alone
;one answers with what it is asked, and what it was asked before
(defq kp_child "tests/scratch/keepers_child.lisp")
(save (cat {(import "lib/task/keepers.inc")} "\n"
	{(defun main () (defq had "") (keeper-child 5000000 (# (defq was had) (if (eql %0 "slow") (task-sleep 100000)) (setq had (cat %0)) (cat %0 " after " was))))} "\n") kp_child)
(defq kp_nodes (length (lisp-nodes :t)) kp_team (Keepers kp_child 2) kp_start (pii-time))
(while (and (> kp_nodes 1) (empty? (. kp_team :up)) (< (- (pii-time) kp_start) (* 5 +second))) (task-sleep 10000))
(defq kp_keys (. kp_team :up))
(assert-true "there are some if there is another node" (or (= kp_nodes 1) (nempty? kp_keys)))
(defq kp_asks (map (lambda (&ignore) (str "ask" (!))) kp_keys) kp_ask (# (. kp_team :ask kp_keys %0) (. kp_team :take 5000000)))
(assert-list-eq "each answers its own, and has none before it" (map (# (cat %0 " after ")) kp_asks) (kp_ask kp_asks))
(assert-list-eq "and keeps what it had" (map (# (cat "more after " %0)) kp_asks) (kp_ask (map (lambda (&ignore) "more") kp_keys)))
;one that is late is late still when what it answers is what it was asked before
(when (nempty? kp_keys)
	(defq kp_val (. (get :farm kp_team) :find (first kp_keys)) kp_late (# (get :late kp_val)))
	;on a loaded machine this task may not be back till the slow one has
	;answered, and it is in time: asked again then
	(defq kp_tries 0)
	(until (or (= (kp_late) 1) (= (++ kp_tries) 10))
		(. kp_team :ask kp_keys (map (lambda (&ignore) "slow") kp_keys))
		(. kp_team :take 1000))
	(assert-eq "not in time is late" 1 (kp_late))
	(task-sleep 300000)
	(. kp_team :ask (list) (list))
	(. kp_team :up)
	(assert-eq "an answer to what was asked before does not mend that" 1 (kp_late))
	(kp_ask kp_asks)
	(assert-eq "one in time does" 0 (kp_late)))
(. kp_team :close)
(pii-remove kp_child)
