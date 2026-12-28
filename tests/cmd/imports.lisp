(report-header "imports: the shortest way to write the path of each import")
(import "lib/task/pipe.inc")

(defun im-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun im-text (path)
	;a source file with an import of the pipes, and one of a file beside it, by
	;the two paths given, among what is not an import of the file: a comment,
	;and one made as a function runs
	(cat ";(import \q" im_long "\q)\n(import \q" (first path) "\q)\n(import \q" (second path)
		"\q) ;and more\n(defun f ()\n\t(import \q" im_long "\q))\nlast"))

;files of this run's own, by its pid
(defq im_name (cat "test_imports_" (str (pii-pid))) im_file (cat "tests/scratch/" im_name ".inc")
	im_text (cat "tests/scratch/" im_name ".txt") im_long (cat "tests/scratch/" im_name "_b.inc")
	im_short (cat "./" im_name "_b.inc")
	im_was (im-text (list "./././lib/task/pipe.inc" im_long))
	;from the root the one is shorter, from the folder it is in the other
	im_is (im-text (list "lib/task/pipe.inc" im_short))
	im_said (cat "File: " im_file "\n- (import \q./././lib/task/pipe.inc\q)\n+ (import \qlib/task/pipe.inc\q)\n"
		"- (import \q" im_long "\q) ;and more\n+ (import \q" im_short "\q) ;and more\n"))
(save im_was im_file)
(save im_was im_text)

(assert-eq "each that would change, what is no source left out" im_said (im-out (cat "imports " im_file " " im_text)))
(assert-eq "and the file is left as it was" im_was (load im_file))
(assert-eq "-w says the same" im_said (im-out (cat "imports -w " im_file)))
(assert-eq "and writes it, no other line changed" (cat im_is "\n") (load im_file))
(assert-eq "after that there is nothing to say" "" (im-out (cat "imports -w " im_file)))

(each (const pii-remove) (list im_file im_text))
