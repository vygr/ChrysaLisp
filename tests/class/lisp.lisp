(report-header "Class lisp.inc: the import that has every class's Lisp part")
(import "class/lisp.inc")

;what each it stands on has, it has: a name of each, of its own file
(assert-true "in, out and stdio have theirs" (every (const lambda-func?) (list in-mbox in-get-state out-set-state stdio-get-args)))
