(report-header "Net ids: a mailbox of its own, as a str, let go of with it")

(defq nc_a (mail-mbox) nc_b (mail-mbox))
(assert-list-eq "it is a str by its class" '(:seq :str :netid) (type-of nc_a))
(assert-eq "of this node" (hex-encode (task-nodeid)) (hex-encode (task-nodeid nc_a)))
(assert-true "each a mailbox of its own" (/= (getf nc_a +net_id_mbox_id) (getf nc_b +net_id_mbox_id)))
(assert-true "of which its characters are enough" (mail-validate (cat "" nc_a)))
(mail-send (cat "" nc_a) "to a copy of it")
(assert-eq "mail to them is its mail" "to a copy of it" (mail-read nc_a))
;when it goes the mailbox does, and the number of it is not had again
(defq nc_was (cat "" nc_b))
(setq nc_b :nil)
(assert-eq "one let go of" :nil (mail-validate nc_was))
(assert-true "nor is it there for the next" (nql nc_was (cat "" (mail-mbox))))
