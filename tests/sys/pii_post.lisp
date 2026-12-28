(report-header "System: the host's posts, a value mailed to a mailbox of the node by the kernel, src/host/events.h")

;how new the host is, the fourth word of (pii-host)
(assert-true "a host is at least as new as +host_can_kill, or older than 3 words" (find (host-new? +host_can_kill) '(:t :nil)))
(assert-eq "no host is as new as 1000" :nil (host-new? 1000))

(cond
	((host-new? +host_can_post)
		(defq hp_mbox (mail-mbox))
		(assert-eq "a post to a mailbox of this node" :t (pii-post hp_mbox 42))
		(defq hp_msg (mail-read hp_mbox))
		(assert-eq "is mailed it, a long" 8 (length hp_msg))
		(assert-eq "the value" 42 (get-long hp_msg 0))
		(assert-eq "another node's mailbox is refused" :nil
			(pii-post (cat (slice hp_mbox 0 +mailbox_id_size) (char 0 +node_id_size)) 1))
		(assert-eq "as is what is not a mailbox" :nil (pii-post "ab" 1))
		;many, each mailed, in the order posted
		(times 100 (pii-post hp_mbox (!)))
		(defq hp_got (list))
		(times 100 (push hp_got (get-long (mail-read hp_mbox) 0)))
		(assert-true "a hundred, in order"
			(and (= (length hp_got) 100) (every (const =) (map! (const !) '() 0 100) hp_got)))
		;a mailbox of this node that is not there, its mail dropped as any is
		(defq hp_gone (cat (char 0x7ffffff0 +mailbox_id_size) (slice (task-mbox) +mailbox_id_size -1)))
		(assert-eq "a post to a mailbox not there is taken" :t (pii-post hp_gone 1))
		(task-sleep 1000)
		(assert-true "and the node goes on" (pii-post hp_mbox 7))
		(assert-eq "its own mail as ever" 7 (get-long (mail-read hp_mbox) 0)))
	(:t (test-skip "the host's posts" "a host that has none")))

(undef (env) 'hp_mbox 'hp_msg 'hp_got 'hp_gone)
