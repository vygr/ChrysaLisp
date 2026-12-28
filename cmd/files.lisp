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
	files . .inc .lisp .md")
(("-d" "--dirs") ,(opt-flag 'opt_d))
(("-i" "--imm") ,(opt-flag 'opt_i))
(("-a" "--all") ,(opt-flag 'opt_a))
))

(defun file-named? (path)
	; (file-named? path) -> :t | :nil
	;is a path a file, not a folder, by its folder's listing
	;(rfind) the place just after the last /
	(defq cut (rfind "/" path) folder (if cut (slice path 0 (dec cut)) ".")
		name (if cut (slice path cut -1) path))
	(bind '(names types) (dir-list folder))
	(and (defq i (find name names)) (eql (elem-get types i) "f")))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_d :nil opt_i :nil opt_a :nil
				args (options stdio usage)))
		;here we are good to go...
		(defq prefix (if (< (length args) 2) "." (second args))
			postfixes (if (< (length args) 3) '("") (slice args 2 -1)))
		(if (ends-with "/" prefix) (setq prefix (most prefix)))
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
						(if (file-named? prefix)
							(if (some (# (ends-with %0 prefix)) postfixes) (list prefix) '())
							(files-all prefix postfixes))))))))
