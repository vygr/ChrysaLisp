(report-header "The loader: a function by its path is the one, and what is no path of one")
(import "class/func/struct.inc")

(defun lc-at (path)
	;where the function of a path is, its kind taken off
	(logand (getf (ffi path) +num_value 0) -8))
(assert-eq "bound twice it is in the one place" (lc-at "class/seq/lisp_first") (lc-at (cat "class/seq/" "lisp_first")))
(assert-true "two of a path that starts the same are two" (/= (lc-at "class/seq/lisp_find") (lc-at "class/seq/lisp_first")))
(each (lambda (path)
		(assert-error (cat "no function, " path) (ffi path) {(ffi path [sym flags]) wrong_types}))
	'("class/seq/lisp_firs" "class/seq/lisp_firstt" "class/seq" "no_such"))
