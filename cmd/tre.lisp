(import "lib/options/options.inc")
(import "service/lock/app.inc")

(defq usage `(
(("-h" "--help")
"Usage: tre [options] in [out]

    options:
        -h --help: this help info.
        -b --binary: write the binary form, not the text.

    A tree, a .tre in its text form or its binary, told
    by its first byte, read and written again: to the
    file out in the text form, or with -b the binary, or
    with no out to stdout. So a binary tree is read by
    eye, and either form made of the other.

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
			((not (defq tree (with-read-lock in (tree-load (file-stream in)))))
				(print "tre: no tree in " in))
			((not out) (tree-save (io-stream 'stdout) tree '() opt_b))
			((with-write-lock out
				(tree-save (file-stream out +file_open_write) tree '() opt_b))))))
