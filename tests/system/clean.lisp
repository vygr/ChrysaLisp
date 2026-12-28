;stands on the whole tree
(report-header "Clean: check finds nothing wrong in any source file of the tree, nor any doc")

;a fault check knows is found the day it is written, not the day it is run
;into: a (# ) with no %0 given to an (each) was written three times in a
;day, and found three times by running it, when check had known of it all
;along. A file check has found nothing in is proved, and is not looked at
;again till it changes, or check does. What a file is given by another it
;imports can change with neither: that is found by tests -a

(defq cl_by "cmd/check.lisp" cl_files (test-tree-files) cl_said (list) cl_new (test-unproven cl_files cl_by))
(when (nempty? cl_new)
	(test-note (cat "check, " (str (length cl_new)) " files"))
	(pipe-run (cat "check " (join cl_new " ")) (# (push cl_said %0))))
(setq cl_said (filter nempty? (split (join cl_said "") "\n")))
;a line begins with the file it is of, then the line in brackets. One that
;does not is an error of check itself, and what it had not come to is not
;known: then none is proved
(defq cl_bad (Fset 11))
(each (# (. cl_bad :insert (slice %0 0 (ifn (find " " %0) -1)))) cl_said)
(defq cl_strange (list))
(. cl_bad :each (# (unless (find %0 cl_files) (push cl_strange %0))))
(if (empty? cl_strange) (test-proven (filter (# (not (. cl_bad :find %0))) cl_files) cl_by))
(assert-list-eq "check finds nothing wrong in any source file of the tree" '() cl_said)
