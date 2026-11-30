(import "lib/options/options.inc")
(import "service/lock/app.inc")

(defq usage `(
(("-h" "--help")
"Usage: tre [options] in [out]

    options:
        -h --help: this help info.
        -b --binary: write the binary form, not the text.

    The trees of a .tre, in its text form or its binary,
    told by the first byte of each, read and written
    again, each after the one before: to the file out
    in the text form, or with -b the binary, or with no
    out to stdout. So a binary tree is read by eye, and
    either form made of the other.

    tre config.tre
    tre -b config.tre config.trb
    tre config.trb config.tre")
(("-b" "--binary") ,(opt-flag 'opt_b))
))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_b :nil args (options stdio usage)))
		;a lock's key is a name, a list is (key timeout)
		(defq in (second args) out (third args))
		(cond
			((not in) (print "tre: no tree named to read"))
			((empty? (defq trees (ifn (with-read-lock in (tree-load-all (file-stream in))) '())))
				(print "tre: no tree in " in))
			((not out) (tree-save-all (io-stream 'stdout) trees '() opt_b))
			((with-write-lock out
				(tree-save-all (file-stream out +file_open_write) trees '() opt_b))))))
