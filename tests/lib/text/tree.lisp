(import "lib/text/tree.inc")

(report-header "Tree: source nested by its brackets, comments kept")

(defun tt-read (text) (tree-read (string-stream text)))

(bind '(tt_nodes tt_open &ignore) (tt-read (cat
			";a file" "\n"
			"\n"
			"(defun add (a b)" "\n"
			"	; (add a b) -> num" "\n"
			"	;both of them" "\n"
			"	(+ a b)) ;after" "\n"
			"(defq s \q(not ; a form)\q k :key n 12)" "\n")))
(assert-eq "nothing left open" 0 tt_open)
(assert-eq "a comment, an empty line, a form, a comment after it, a form" "(:comment :blank :form :comment :form)" (str (map (const first) tt_nodes)))
(assert-eq "the lines a form is on" "(3 6)" (str (list (second (third tt_nodes)) (elem-get (third tt_nodes) 3))))
(defq tt_fn (tree-form? (third tt_nodes) "defun"))
(assert-true "it is a defun" tt_fn)
(assert-true "and not a defq" (not (tree-form? (third tt_nodes) "defq")))
(assert-eq "its name" "add" (third (second tt_fn)))
(assert-eq "its parameters" "(a b)" (tree-text (third tt_fn)))
(assert-eq "what is said of it" "(\q; (add a b) -> num\q \q;both of them\q)" (str (map (const third) (tree-said (third tt_nodes) tt_nodes 2))))
(assert-eq "and the lines that is on" "(4 5)" (str (map (const second) (tree-said (third tt_nodes) tt_nodes 2))))
(bind '(tt_one &ignore) (tt-read "(ffi path name) ;a note\n;of it\n;more\n\n;not of it"))
(assert-eq "of a form on one line, the lines after it" "(\q;of it\q \q;more\q)" (str (map (const third) (tree-said (first tt_one) tt_one 0))))
(bind '(tt_one &ignore) (tt-read "(defun f (a) ;a note\n	(g a)\n	;later\n	a)"))
(assert-eq "a note on its first line, and a comment after its code, are not of it" "()" (str (tree-said (first tt_one) tt_one 0)))
(assert-eq "it on a line" "(defun add (a b) (+ a b))" (tree-text (third tt_nodes)))
(assert-eq "brackets and a ; in a string are of the string" "(:symbol :symbol :string1 :symbol :keysym :symbol :number)"
	(str (map (const first) (third (last tt_nodes)))))
(assert-eq "one not closed" 2 (second (tt-read "(a (b c")))
;a string in braces that goes over lines and ends with the first character of one
(bind '(tt_nodes tt_open &ignore) (tt-read "(cat {one (\n} x {two\n})\n(b)"))
(assert-eq "it ends there, and what is after is code" "(0 2)" (str (list tt_open (length tt_nodes))))
;given heads, the forms at the top of them alone, each at the start of its
;line, and the lines between read only for a string they leave open
(bind '(tt_nodes tt_open &ignore) (tree-read (string-stream (cat
				"(import \qa.inc\q)" "\n"
				";a comment" "\n"
				"(defun f ()" "\n"
				"	(import \qb.inc\q))" "\n"
				"(include {c.inc}) (defq y 1)" "\n"
				"(defq s {" "\n"
				"(import \qin a string\q)" "\n"
				"})" "\n"
				"(import \qd.inc\q)")) :nil '("import" "include")))
(assert-eq "only the forms of the heads at the top, not in a string" "(1 5 9)" (str (map (const second) tt_nodes)))
(assert-eq "each whole" "(import \qa.inc\q)" (tree-text (first tt_nodes)))
(assert-eq "and nothing left open" 0 tt_open)
(import "lib/files/files.inc")
;every source file of the library is whole
(defq tt_bad (list))
(each (lambda (file)
		(when (defq s (file-stream file))
			(if (/= 0 (second (tree-read s))) (push tt_bad file)))
		(task-slice))
	(files-all "./lib" '(".inc" ".vp" ".lisp")))
(assert-eq "no file of lib has a bracket left open" "()" (str tt_bad))
