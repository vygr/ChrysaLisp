(import "lib/task/child.inc")
(import "./think.inc")

;a child of ./think.inc

(defun think (state deep)
	; (think state deep) -> (done nodes worth best)
	(mind-search (mind-of state) deep table (const (dec (<< 1 +think_power))) (# (table-think-on? mbox deep))))

(defun work (msg mbox)
	(table-thinks msg mbox mind-table think))

(defun main ()
	(job-child (const (* 5 +second)) (const work)))
