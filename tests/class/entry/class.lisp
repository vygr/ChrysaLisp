(report-header "Entries: the name of a mailbox, said as long as it is held")

;each is of a name no other run beside this one has
(defq ey_name (cat "EyClass" (hex-encode (slice (task-mbox) 0 8))) ey_mbox (mail-mbox))
(defun ey-said () (length (mail-enquire (cat ey_name ","))))
(defq ey_a (mail-declare ey_mbox ey_name "a") ey_b (mail-declare (task-mbox) ey_name "b"))
(assert-eq "two of a name are two" 2 (ey-said))
(assert-list-eq "one is a str by its class" '(:seq :str :entry) (type-of ey_a))
(assert-true "its text is what an enquiry gets" (find (cat "" ey_a) (map (# (cat "" %0)) (mail-enquire (cat ey_name ",")))))
(defq ey_more (list ey_a ey_a))
(setq ey_a :nil)
(assert-eq "one held somewhere yet is said yet" 2 (ey-said))
(assert-eq "one of which only its text is held is not" 1
	(progn (setq ey_a (cat "" (first ey_more)) ey_more :nil) (ey-said)))
(setq ey_b :nil)
(assert-eq "and none once none is held" 0 (ey-said))
