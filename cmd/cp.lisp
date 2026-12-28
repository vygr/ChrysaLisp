(import "lib/task/options.inc")
(import "service/lock/app.inc")
(import "lib/files/files.inc")

(defq usage `(
(("-h" "--help")
"Usage: cp [options] path1 path2

    options:
        -h --help: this help info.

    Copy file path1 to path2. If it can not be, that is said.")
))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq args (options stdio usage))
			(= (length args) 3))
		(bind '(src_path dst_path) (rest args))
		(defq info (pii-fstat dst_path))
		(cond
			((eql (path-to-absolute src_path "") (path-to-absolute dst_path ""))
				(print "They are the one file: " src_path))
			;a folder is not asked for: its lock waits for that of the file in it
			((and (nand info (folder-mode? (elem-get info +fstat_mode)))
				(with-read-lock src_path
					(with-write-lock dst_path
						(file-copy src_path dst_path)))))
			(:t (print "Could not copy " src_path " to " dst_path)))))
