(report-header "Whiteboard diagrams: the child that makes those of the docs, on a node with no desktop")
(import "lib/task/jobs.inc")

;a script that makes a board's diagram, and one that goes wrong
(defq dc_out "tests/scratch/diagram_child.cwb"
	dc_good "tests/scratch/diagram_child_good.lisp" dc_bad "tests/scratch/diagram_child_bad.lisp" dc_said "")
(save (cat {(import "lib/cwb/board.inc")
(import "lib/cwb/diagram.inc")
(defq doc (cwb-doc 100 80))
(cwb-add doc (cwb-shape (cwb-d-rect 10 10 60 40)))
(diagram-save doc "} dc_out {")
}) dc_good)
(save "(throw {a diagram gone wrong} 1)\n" dc_bad)
(pii-remove dc_out)
(jobs-farm "lib/cwb/diagram_child.lisp"
	(list (cat (str-alloc +job_size) (str (list (list :script dc_good) (list :script dc_bad)))))
	(list 1 1 1) (const (* 10 +second))
	(lambda (msg herd)
		(setq dc_said (slice msg +job_reply_size -1))
		(. herd :answered msg)))
(assert-true "a script's diagram is made and saved" (> (age dc_out) 0))
(assert-list-eq "what went wrong with another is said, by its file, and nothing of the one that did not" '(:t :nil)
	(map (# (if (found? dc_said %0) :t)) (list dc_bad dc_good)))
(each (const pii-remove) (list dc_out dc_good dc_bad))
