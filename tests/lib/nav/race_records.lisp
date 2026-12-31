(report-header "Race records: the drivers that are kept are read by the names of their records")
(import "lib/nav/race_records.inc")
(import "lib/collections/tree.inc")

(assert-list-eq "a training is a roster and its own after it" (list +roster_size (inc +roster_size)) (list +training_published +training_size))

;the drivers of the Drive demo as they are in the tree
(defq nr_kept (tree-load (file-stream "apps/demos/drive/drivers.tre")) nr_drivers (elem-get nr_kept +roster_drivers))
(assert-eq "a file of them is a roster" +roster_size (length nr_kept))
;who it came from, the last, is not there for one that is its own
(assert-list-eq "with drivers, each an entry whole, each id under the next, and none twice" '(:t :t) (list
	(and (nempty? nr_drivers) (every (# (<= +entry_more (length %0) +entry_size)) nr_drivers) :t)
	(and (every (# (< (elem-get %0 +entry_id) (elem-get nr_kept +roster_next))) nr_drivers)
		(= (length nr_drivers) (length (unique (sort (map (# (elem-get %0 +entry_id)) nr_drivers) (const -))))) :t)))
(defun nr-params (description)
	; (nr-params description) -> num
	;how many numbers a net of dense layers has, a weight from each before
	;to each and one more of its own
	(defq had 0 sum 0)
	(each (lambda ((kind n &ignore))
			(case kind
				(:input (setq had n))
				(:dense (setq sum (+ sum (* (inc had) n)) had n)))) description)
	sum)
(assert-list-eq "each has the numbers its description calls for" (map (# (nr-params (elem-get %0 +entry_description))) nr_drivers)
	(map (# (length (elem-get %0 +entry_params))) nr_drivers))
(assert-list-eq "of the kind it says, and a colour that is seen" '(:t :t) (list
	(if (every (# (doubles?? (elem-get %0 +entry_params))) (filter (# (eql (elem-get %0 +entry_kind) :doubles)) nr_drivers)) :t)
	(if (every (# (= (>>> (elem-get %0 +entry_argb) 24) 0xff)) nr_drivers) :t)))
