;the crew trained, ./train.lisp, till it is asked to stop, as a task of its own:
;what the Telemetry app starts, on a node that shows no desktop
(defun main ()
	;all of it read before it runs, so an edit as it runs is nothing to it
	(import "apps/demos/robots/train.lisp")
	(robots-train))
