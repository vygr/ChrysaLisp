(report-header "Sync service: a tree at its waypoint is offered to the herd")
(import "lib/files/sync.inc")

;the child that offers, in a task of this test's own, told of three that
;take a sync: this machine, one of a host with no modes, and one of
;another machine, each a mailbox here. A Windows host offers to none, so
;this one is taken not to be one, whatever it is
(defq ss_root (cat "tests/scratch/sync_spread_" (str (pii-pid))) ss_ready (mail-mbox) ss_done (mail-mbox)
	ss_mine (mail-mbox) ss_windows (mail-mbox) ss_other (mail-mbox))
(save "/waypoint\n" (cat ss_root "/.gitignore"))
(save "a tree" (cat ss_root "/kept.txt"))
(open-task (str `(progn
	(defq main :nil)
	(import "lib/files/sync.inc")
	(redefun sync-services (&optional name)
		(if (eql name "*A name") (map (lambda ((mbox id machine)) (list (hex-decode mbox) id machine "."))
			'((,(hex-encode ss_mine) ,(hex-encode (system-id)) "arm64/Darwin") (,(hex-encode ss_windows) "ffff" "x86_64/Windows")
				(,(hex-encode ss_other) "eeee" "arm64/Linux")))))
	(redefun sync-no-modes? (machine) (ends-with "/Windows" machine))
	(import "service/sync/spread.lisp")
	(mail-send (hex-decode ,(hex-encode ss_ready)) (task-mbox))
	(child-run ,(cat "*A name\n" ss_root))
	(mail-send (hex-decode ,(hex-encode ss_done)) "gone")))
	(task-nodeid) +kn_call_pin 0 (mail-mbox))
(defq ss_task (mail-read ss_ready) ss_text (sync-waypoint-text "abcd" 100 (sync-top ss_root)))

;told to while it is at no waypoint, and then again at one: what is heard
;first is of the second
(mail-send ss_task "go")
(save ss_text (cat ss_root "/waypoint"))
(mail-send ss_task "go")
(defq ss_msg (mail-read ss_other))
(assert-eq "it says who it is, first" +sync_type_from (getf ss_msg +sync_rpc_type))
(assert-eq "and only as the herd" 1 (getf ss_msg +sync_rpc_mode))
(assert-eq "and the waypoint it is at" ss_text (slice ss_msg +sync_rpc_data -1))
(defun ss-refuse (msg) (mail-send (getf msg +sync_rpc_reply_id) (setf-> (str-alloc +sync_reply_size) (+sync_reply_status -6))))
(ss-refuse ss_msg)

;a change of its own, and it is not offered: told to stop after, it stops
(save "another" (cat ss_root "/kept.txt"))
(mail-send ss_task "go")
(mail-send ss_task "")
(assert-eq "told to stop, it stops" "gone" (mail-read ss_done))
(assert-eq "neither this machine nor one with no modes is offered it" :nil (mail-poll (list ss_mine ss_windows)))
(pii-remove ss_root)
