;the drivers trained, train.lisp, as a task of its own: what the app starts,
;on a node that shows no desktop, when it would watch them and none are
(defun main ()
	;all of it read before it runs, so an edit as it runs is nothing to it
	(import "apps/demos/drive/train.lisp")
	(train-run))
