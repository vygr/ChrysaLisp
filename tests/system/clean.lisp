;stands on the whole tree
(report-header "Clean: check finds nothing wrong in any source file of the tree, nor any doc")

;a fault check knows is found the day it is written, not the day it is run
;into: a (# ) with no %0 given to an (each) was written three times in a
;day, and found three times by running it, when check had known of it all
;along. A file check has found nothing in is proved, and is not looked at
;again till it changes, or check does. What a file is given by another it
;imports can change with neither: that is found by tests -a

;a part of the files at a time, and how far it has got said between: all
;of them at once says nothing till it is done, more than five minutes on
;one emulated node, and the suite takes a batch that quiet for one whose
;node has gone and starts it again beside itself, (test-farm-told)
(defq cl_by "cmd/check.lisp" cl_files (test-tree-files) cl_said (list)
	cl_parts (partition (test-unproven cl_files cl_by) 150))
(each (lambda (part)
		(pipe-run (cat "check -j 40 " (join part " ")) (# (push cl_said %0)))
		(test-note (cat "check, part " (str (inc (!))) " of " (str (length cl_parts)))))
	cl_parts)
(setq cl_said (filter nempty? (split (join cl_said "") "\n")))
;a line begins with the file it is of, then the line in brackets
(defq cl_bad (Fset 11))
(each (# (. cl_bad :insert (slice %0 0 (ifn (find " " %0) -1)))) cl_said)
(test-proven (filter (# (not (. cl_bad :find %0))) cl_files) cl_by)
(assert-list-eq "check finds nothing wrong in any source file of the tree" '() cl_said)
