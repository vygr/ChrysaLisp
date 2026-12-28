(import "lib/options/options.inc")
(import "lib/task/cmd.inc")

(defq usage `(
(("-h" "--help")
"Usage: template [options] [path] ...

    options:
        -h --help: this help info.
        -j --jobs num: max files per batch, default 0, as suits.

    Template command app for you to copy as
    a starting point.

    Add your description here.

    If no paths given on command line
    then will take paths from stdin.")
(("-j" "--jobs") ,(opt-num 'opt_j))
))

;do the work on a file
(defun work (file)
	(print "Work on file: " file))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_j 0 args (options stdio usage)))
		;from args ?
		(if (empty? (defq jobs (rest args)))
			;no, so from stdin
			(lines! (# (push jobs %0) :nil) (io-stream 'stdin)))
		;the work done here, or by a farm of this command if there is more of
		;it than a batch, -j, 0 for as many as suits
		(farm-files (first args) jobs opt_j (# (each (const work) %0)))))
