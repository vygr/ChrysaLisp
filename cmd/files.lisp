(import "lib/task/options.inc")
(import "lib/files/files.inc")

(defq usage `(
(("-h" "--help")
"Usage: files [options] [prefix] [postfix ...]

    options:
        -h --help: this help info.
        -i --imm: immediate dependencies.
        -a --all: all dependencies.
        -d --dirs: directories.

    Find all paths that match the prefix and any of
    the postfixes. A prefix that names a file is that
    file, if it ends with one of them.

        prefix default \q.\q
		postfix default \q\q

	eg.
	files -a apps/ .lisp
	files . .inc .lisp .md
	files lib/math/ve .inc")
(("-d" "--dirs") ,(opt-flag 'opt_d))
(("-i" "--imm") ,(opt-flag 'opt_i))
(("-a" "--all") ,(opt-flag 'opt_a))
))

(defun files-of (prefix postfixes)
	; (files-of prefix postfixes) -> (path ...)
	;the files of a folder and all under it, the file of that name, or, of a
	;prefix that is neither, those of its folder that begin so. With a / on
	;its end it is a folder and nothing else
	(if (defq whole (ends-with "/" prefix)) (setq prefix (most prefix)))
	;(rfind) the place just after the last /
	(defq cut (rfind "/" prefix) folder (if cut (slice prefix 0 (dec cut)) ".")
		name (if cut (slice prefix cut -1) prefix))
	(bind '(names types) (dir-list folder))
	(cond
		((and (defq i (find name names)) (eql (elem-get types i) "f"))
			(if (some (# (ends-with %0 prefix)) postfixes) (list prefix) '()))
		((or i whole (find name '("." ".."))) (files-all prefix postfixes))
		(:t (setq prefix (if cut prefix (cat "./" prefix)))
			(filter (# (starts-with prefix %0)) (files-all folder postfixes)))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_d :nil opt_i :nil opt_a :nil
				args (options stdio usage)))
		;here we are good to go...
		(defq prefix (if (< (length args) 2) "." (second args))
			postfixes (if (< (length args) 3) '("") (slice args 2 -1)))
		;got our ducks in order, so we use a lathe... a reduction ladder !
		(each (const print) (usort
				(reduce (lambda (files (option func)) (if option (func files) files))
					;the tools we apply to the workpiece... sequentially
					(list
						(list opt_i (# (usort (flatten (map (const files-depends) %0)))))
						(list opt_a (const files-all-depends))
						(list opt_d (const files-dirs)))
					;the initial list of files, from the command line filters.
					(map (# (if (starts-with "./" %0) (slice %0 2 -1) %0))
						(files-of prefix postfixes)))))))
