(import "lib/task/child.inc")
(import "./think.inc")

;a child of ./think.inc

(defq
	;how many positions between two looks at its mail, some 3 ms
	+many 20000
	mind (mind-new))

(defun think (state deep)
	; (think state deep) -> (done nodes worth best)
	(mind-state-set mind state)
	(mind-ask mind (neg +worth_most) +worth_most deep)
	(defq done :nil)
	(while (nor (setq done (mind-think mind table +many)) (not (table-think-on? mbox deep))))
	(list done (getf mind +mind_nodes) (getf mind +mind_value) (getf mind +mind_best)))

(defun work (msg mbox)
	(table-thinks msg mbox mind-table think))

(defun main ()
	(job-child (const (* 5 +second)) (const work)))
