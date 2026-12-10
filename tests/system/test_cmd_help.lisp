(report-header "Commands: the help of each is one string")

;what it looks at is every command's source, found as it runs
;stands on the files of cmd .lisp

(import "lib/files/files.inc")

;A command's help is the string of its -h entry, "Usage: ...", and a "
;in it ends it there: what follows is read as more of the entry, the help
;printed and the docs made of it are cut short, and nothing says so. A
;quote in a help is written \q. So the help of each command, from "Usage
;to its first ", must be the whole entry, its ) next
(defq ch_help "\qUsage[^\q]*\q\\)" ch_cut (list))
(each (lambda (file)
		(defq text (load file))
		(and (nempty? (matches text "\qUsage")) (empty? (matches text ch_help))
			(push ch_cut file)))
	(files-all "cmd" '(".lisp")))
(assert-list-eq "no command's help is ended by a quote in it" '() ch_cut)
(assert-true "the pattern takes a help that is whole"
	(nempty? (matches "(\qUsage: x [y]\n\n    a \\q!word!\\q\n\q)" ch_help)))
(assert-true "and not one a quote ends"
	(empty? (matches "(\qUsage: x [y]\n\n    a \q!word!\q\n\q)" ch_help)))
