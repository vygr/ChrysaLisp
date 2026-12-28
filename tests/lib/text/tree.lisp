;assures cmd/check lib/files/files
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
(assert-eq "one closed that was not open is left out" "(0 1)" (str (list (second (defq tt_r (tt-read "a) (b)"))) (length (filter (# (eql (first %0) :form)) (first tt_r))))))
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
;every source file of the system is whole
(import "lib/files/files.inc")
;what a file imports, includes and makes, by those heads
(assert-true "a method a file makes" (some (# (and (eql (first %0) "def-method") (eql (third %0) ":list") (eql (elem-get %0 3) ":deinit")))
		(files-scan "class/list/class.vp")))
(assert-eq "a name made by (path-to-absolute)" "lib/crypto/sha256_blocks"
	(third (first (filter (# (eql (first %0) "def-func")) (files-scan "lib/crypto/lisp.vp")))))
(assert-eq "a name of a quoted symbol" "sys/statics/statics"
	(third (first (filter (# (eql (first %0) "def-func")) (files-scan "sys/statics/class.vp")))))
(assert-true "what a file imports" (find "gui/lisp.inc" (files-depends "cmd/input.lisp")))
(assert-eq "not an import of a path worked out as it runs" (length (filter (# (eql (first %0) "import")) (files-scan "cmd/input.lisp")))
	(length (files-depends "cmd/input.lisp")))
(assert-eq "files-scan of other heads, the class a class.inc makes" "def-class :lisp"
	(join (map (# (elem-get (first (files-scan "class/lisp/class.inc" :nil '("def-class"))) %0)) '(0 2)) " "))
(defq tt_bad (list))
(each (lambda (file)
		(when (defq s (file-stream file))
			(if (/= 0 (second (tree-read s))) (push tt_bad file)))
		(task-slice))
	(files-all "./lib" '(".inc" ".vp" ".lisp")))
(assert-eq "no file of lib has a bracket left open" "()" (str tt_bad))

;a file given by another its names is known by its path from the root,
;./ before it or not: service/gui's are given the system's and the GUI's
(defq tt_dot (list))
(pipe-run "check -c unbound ./service/gui/app_impl.lisp" (# (push tt_dot %0)))
(assert-eq "check of a path with ./ before it knows what the file is given" ""
	(join tt_dot ""))

;the check command, cmd/check.lisp, reads the tree: what can be seen to be wrong from the source
(defq tt_file "tests/scratch/tmp_check_test.lisp" tt_lf "\n")
(defun tt-check (checks &rest lines)
	;what check says of a file of these lines, each line it says less the name of the file
	(save (apply (const cat) (map (# (cat %0 tt_lf)) lines)) tt_file)
	(defq said (list))
	(pipe-run (cat "check -c " checks " " tt_file) (# (push said %0)))
	(map (# (slice %0 (inc (length tt_file)) -1)) (filter (const nempty?) (split (join said "") tt_lf))))
;check never stops: a quoted thing, which forms-of makes a node of its own,
;in each place of each form a rule looks at, given to every check at once,
;at the top of a function and in the function of an iterator; what it
;finds may be anything, but never a fault of its own
(defq tt_heads '("each" "map" "some" "every" "notany" "filter" "reduce" "each!" "map!" "some!" "reduce!"
		"slice" "rest" "most" "reverse" "elem-get" "char" "cat" "defq" "setq" "bind" "and" "or" "cond"
		"if" "ifn" "when" "unless" "length" "list" "str" "find" "push" "getf" "setf" "lambda" "#" "const"
		"eql" "nql" "split" "join" "apply" "times" "while" "progn" "max" "min")
	tt_quoted '("'(1 2)" "'x" "`(a ,b ~c)" "'(:d7 :d8 :d9)" "'((1 2) 3)"))
(defq tt_lines (list "(defun tt-f (x xs)")
	;and each of those inside a part or a form of one, as what a head is given
	tt_parts '("slice" "rest" "most" "reverse" "elem-get" "length" "cat" "list"))
(each (lambda (head)
		(each (lambda (q)
				(push tt_lines (cat "	(" head " " q " " q " " q ")")
					(cat "	(each (lambda ((a b)) (" head " " q " (elem-get " q " (!)) a)) xs)"))
				(each (lambda (part)
						(defq p (cat "(" part " " q " 0 1)"))
						(push tt_lines (cat "	(" head " f " p " " p ")")))
					tt_parts))
			tt_quoted))
	tt_heads)
;and last a line it always finds something wrong with, so it is seen to
;have gone to the end of the file: a check that stopped says nothing more
(push tt_lines "	x)" "(if tt_a tt_b (progn tt_c tt_d))")
(save (apply (const cat) (map (# (cat %0 tt_lf)) tt_lines)) tt_file)
(defq tt_said (list))
(pipe-run (cat "check " tt_file) (# (push tt_said %0)))
(setq tt_said (split (join tt_said "") tt_lf))
(assert-list-eq "check never stops: quoted things in every place, every check, no fault"
	'() (filter (# (starts-with (cat tt_file " (0) fault:") %0)) tt_said))
(assert-true "and it goes to the end of the file"
	(find (cat tt_file " (" (str (length tt_lines)) ") progn: a (progn) round the else of an (if)") tt_said))
(assert-list-eq "progn: round the else of an if and of an ifn, and all of the body of a when; not the first form of an if, nor one in a string or a comment"
	'("(1) progn: a (progn) round the else of an (if)" "(4) progn: a (progn) round the else of an (ifn)"
		"(5) progn: a (progn) is all the body of a (when)")
	(tt-check "progn" "(if a b (progn c d))" "(ifn a b" "	;note" "	(progn c))" "(when a (progn b c))" "(if a (progn b) c)"
		"(while x (progn y) z)" "{(if a b (progn c))}" ";(if a b (progn c))"))
;a quote before a form is not a form, and what it quotes is code being
;made, not a (progn) that is run: (if tst `(progn ~body)) has no else at all
(assert-list-eq "progn: a quoted one is not said, one after a quoted thing is, and nothing inside a quoted form"
	'("(3) progn: a (progn) round the else of an (if)")
	(tt-check "progn" "(if a `(progn ~e))" "(if a `(progn b) `(progn c))" "(if a b 'x (progn c))" "(when a `(progn ,b))"
		"(str `(if a b (progn c)))"))
;a (progn) that is all the body of a (defun), a (defmacro) or a (lambda) is
;as much one as the body of a (when): not of a (# ), whose body is one form
;and may need a progn, one after a body form, nor a quoted one
(assert-list-eq "progn: all the body of a (defun), a (defmacro) or a (lambda); not of a (# ), one after a body form, nor a quoted one"
	'("(1) progn: a (progn) is all the body of a (defun)" "(2) progn: a (progn) is all the body of a (defmacro)"
		"(3) progn: a (progn) is all the body of a (lambda)")
	(tt-check "progn" "(defun f (x) (progn x x))" "(defmacro m (x) (progn x))" "(lambda (x) (progn x x))"
		"(# (progn %0 %0))" "(defun f (x) (progn x) x)" "(defmacro m (x) `(progn ,x))"))
;a name against its kind: callable code kebab-case, a variable snake_case; a
;class, an acronym, a flag letter or a VP function's path is no fault, nor a
;(defq) or (setq) given a callable, which is kebab-case. A (defq) of pairs is
;gone over at the names alone, the odd places, each with the value after it
(assert-list-eq "names: a _ in the name of a (defun), a - in a parameter or in a name a (defq) or (setq) makes, camelCase"
	'("(1) names: my_fn is the name of a callable with a _, only a variable has an _"
		"(2) names: a-b is a variable with a -, a variable is snake_case"
		"(3) names: row-count is a variable with a -, a variable is snake_case"
		"(4) names: my-var is a variable with a -, a variable is snake_case"
		"(5) names: the-count is a variable with a -, a variable is snake_case"
		"(6) names: +my-const is a variable with a -, a variable is snake_case"
		"(7) names: aValue is camelCase, a variable is snake_case, callable code kebab-case"
		"(8) names: rowCount is camelCase, a variable is snake_case, callable code kebab-case"
		"(9) names: b-c is a variable with a -, a variable is snake_case")
	(tt-check "names" "(defun my_fn (x) x)" "(defun f (a-b) a-b)" "(lambda (row-count) row-count)" "(defq my-var 1)"
		"(setq the-count 2)" "(defq +my-const 3)" "(defun f (aValue) aValue)" "(defq rowCount 0)" "(defq a 1 b-c 2)"))
(assert-list-eq "names: not kebab-case, a snake_case parameter, a class, an acronym, a flag letter, a (defq) or (setq) of a callable, a VP function's path, &rest, a keysym, nor a camelCase value of a (defq)"
	'()
	(tt-check "names" "(defun my-fn (a_b) a_b)" "(defun Tween (x) x)" "(defun PNG-load (path) path)" "(defq opt_C 0)"
		"(defq slots-of (lambda (x) x))" "(defq f-g (# %0))" "(defq h-k some-fn)" "(defun class/array/get_cap ())"
		"(defun f (&rest xs) xs)" "(defq :key 1)" "(defq x someThing y 1)"))
(assert-list-eq "scan: a ( beginning a line inside a form that opens a head read at the top, and one at the top that files-scan looks for that does not begin its line; not one of another head, one in a string, nor a (defq) at the top not beginning its line"
	'("(2) scan: (defq) begins a line inside a form, (tree-read) of heads takes it for one at the top"
		"(7) scan: (import) at the top does not begin its line, (tree-read) of heads does not see it")
	(tt-check "scan" "(defun f ()" "(defq a 1)" "(bind '(x) y)" "	(print \q" "(defq b 2)\q)" "	a)"
		" (import \qx.inc\q)" "	(defq c 3)"))
(assert-list-eq "layout: an indent of spaces, a space after the tabs, a space or a tab at the end, of code and of a comment, and a carriage return; not a line begun or ended inside a string, nor a comment after code"
	'("(2) layout: indented by spaces, the tree indents with tabs"
		"(3) layout: a space in the indent after its tabs, the tree indents with tabs"
		"(4) layout: a space or a tab at the end of the line"
		"(5) layout: a space or a tab at the end of the line"
		"(9) layout: a space or a tab at the end of the line"
		"(10) layout: a carriage return, the tree's lines end with a line feed alone")
	(tt-check "layout" "(defun f ()" "  (print 1)" "\t (print 2)" "\t(print 3) " "\t(print 4)\t"
		"\t(print {a" "  b " "c}))" "; a comment " (cat "(print 5)" (char 13)) "(print 6) ; said"))
(save "(print 1)" tt_file)
(defq tt_said (list))
(pipe-run (cat "check -c layout " tt_file) (# (push tt_said %0)))
(assert-eq "layout: a file that does not end with a line feed"
	(cat tt_file " (1) layout: the file does not end with a line feed")
	(first (filter (const nempty?) (split (join tt_said "") tt_lf))))
;a name every task has, of root.inc, of what a desktop's apps share, a
;function and a constant; not a value, nor a name of its own
(assert-list-eq "override: a (defun) or a (defq) of a name that is had already" '("(1)" "(2)" "(3)")
	(map (# (first (split %0 " ")))
		(tt-check "override" "(defun reach (a) a)" "(defun app-canvas () 1)" "(defq my_a 1 +app_timer_rate 2)"
			"(defq my_b +double_1 my_c +app_timer_rate)" "(defun my-own (a) a)")))
(defq tt_doc "tests/scratch/tmp_check_test.md" tt_said (list))
(save (apply (const cat) (map (# (cat %0 tt_lf)) (list "# A heading" "*\tunder a heading" "" "Text."
		"*\tafter text" "\tits second line" "\t*\ta sub-item" "" "*\tspaced" "1. a number" "- a dash"
		"```" "*\tin code" "```" "*\tafter code" "**Bold** text"))) tt_doc)
(pipe-run (cat "check -c bullets " tt_doc) (# (push tt_said %0)))
(assert-list-eq "bullets: an item of a list, a sub-item, a number or a dash, after a line of text or code; not under a heading, after a blank line, in code, nor bold text"
	(map (# (cat "(" (str %0) ") bullets: an item of a list with no blank line before it, the tree's docs have one before each"))
		'(5 7 10 11 15))
	(map (# (slice %0 (inc (length tt_doc)) -1)) (filter (const nempty?) (split (join tt_said "") tt_lf))))
(pipe-run (cat "rm " tt_doc) (lambda (&ignore) :nil))
(assert-list-eq "class: a string of characters not in order, given where a class is looked up; one in order, one of one, and a (char-class) are not"
	(list "(2) class: \qba\q given to (bskip) is not in order, (char-class \qba\q)"
		"(5) class: \q ;\\t\q given to (trim) is not in order, (char-class \q ;\\t\q)")
	(tt-check "class" "(bskip \qab\q s 0)" "(bskip \qba\q s 0)"
		"(bfind c \qx\q)" "(split s (char-class \qba\q))"
		"(trim s \q ;\\t\q)"))
(assert-list-eq "zero: a number with a point that is 0 as a fixed, and is not written 0"
	'("(1) zero: 0.000001 is too small for a fixed, it is 0" "(3) zero: -0.000005 is too small for a fixed, it is 0")
	(tt-check "zero" "(n2d 0.000001)" "(+ 0.0 0.5 0.00002 100 0)" "(* x -0.000005)"))
(assert-list-eq "number: a number written with what is not a digit of its base, which the reader leaves out; hex, octal, binary, a point, a + name and a - name are not"
	'("(1) number: -1e9 is read as -1, the reader leaves out all from the first that is not a digit of its base"
		"(1) number: 1e9 is read as 1, the reader leaves out all from the first that is not a digit of its base"
		"(3) number: 0xfg is read as 0xf, the reader leaves out all from the first that is not a digit of its base"
		"(4) number: 0b102 is read as 0b10, the reader leaves out all from the first that is not a digit of its base"
		"(5) number: 1.2.3 is read as 1.2, the reader leaves out all from the first that is not a digit of its base"
		"(6) number: 12ab is read as 12, the reader leaves out all from the first that is not a digit of its base")
	(tt-check "number" "(n2d 1e9) (n2d -1e9)" "(+ 0xff 0XFF 0o17 0b101 1.5 -2.25 60 +double_1 -x)" "(+ 0xfg 1)"
		"(+ 0b102 1)" "(+ 1.2.3 1)" "(+ 12ab 1)"))
(assert-list-eq "shadow: a name of the system as a test of an and, an or, or a clause of a cond; not where it is given to a function"
	'("(1) shadow: first as a test of (and) is taken as the function of the system, not the variable"
		"(2) shadow: list as a test of (or) is taken as the function of the system, not the variable"
		"(3) shadow: cat as a test of (cond) is taken as the function of the system, not the variable")
	(tt-check "shadow" "(and first (> x 0))" "(or x list)" "(cond (cat 1) ((cat) 2) (mine 3))" "(if first 1 2)" "(and (first x) mine)"))
(assert-list-eq "const: a + name given a list of strings or of numbers quoted once; not one quoted twice, nor one that begins with a name"
	'("(1) const: +a is a list quoted once, ''(...)" "(4) const: +n is a list quoted once, ''(...)")
	(tt-check "const" "(defq +a '(\q.md\q) b '(1 2)"
		"	+c ''(\q.md\q)" "	+d '(lambda))" "(defq +n '(1 2 3))"))
(assert-list-eq "style: an if of a progn with no else, an if of a not with an else and with none, a cond of one clause"
	'("(1) style: (if tst (progn ...)) with no else is a (when)" "(2) style: (if (not tst) form else ...) is an (ifn tst form else ...)"
		"(3) style: a (cond) of one clause" "(7) style: (if (not tst) form) with no else is a (unless tst form)")
	(tt-check "style" "(if a (progn b c))" "(if (not a) b c)" "(cond ((a) b))" "(if a (progn b) c)" "(cond ((a) b) (:t c))" "(cond)"
		"(if (not a) b)"))
(assert-list-eq "style: and of an ifn and a condn, the other way about"
	'("(1) style: (ifn tst (progn ...)) with no else is a (unless)" "(2) style: (ifn (not tst) form else ...) is an (if tst form else ...)"
		"(3) style: a (condn) of one clause" "(5) style: (ifn (not tst) form) with no else is a (when tst form)")
	(tt-check "style" "(ifn a (progn b c))" "(ifn (not a) b c)" "(condn ((a) b))" "(condn ((a) b) (:t c))" "(ifn (not a) b)" "(ifn a b c)"))
(assert-list-eq "style: a when, or an if with no else, of an and and one form; not with two forms, nor an if with an else"
	'("(1) style: (when (and ...) form) is an (and ... form)" "(2) style: (if (and ...) form) is an (and ... form)")
	(tt-check "style" "(when (and a b) c)" "(if (and a b) c)" "(when (and a b) c d)" "(if (and a b) c d)" "(when (or a b) c)" "(when a (and b c))"))
(assert-list-eq "style: a not of an or, an and, an eql, and an = of two; not an = of three, a nql, nor a not of two"
	'("(1) style: (not (or ...)) is a (nor ...)" "(2) style: (not (and ...)) is a (nand ...)"
		"(3) style: (not (eql ...)) is a (nql ...)" "(4) style: (not (= a b)) is a (/= a b)")
	(tt-check "style" "(not (or a b))" "(not (and a b))" "(not (eql a b))" "(not (= a b))" "(not (= a b c))"
		"(nql a b)" "(not (eql a b) c)"))
(assert-list-eq "style: nempty? and empty? of what can be :nil; not of a filter, a get, a name"
	'("(1) style: (nempty? (some ...)) of :nil is :t, :nil a string: ask the value itself"
		"(2) style: (empty? (load ...)) of :nil is :nil, :nil a string: ask the value itself"
		"(3) style: (nempty? (mail-read-timeout ...)) of :nil is :t, :nil a string: ask the value itself")
	(tt-check "style" "(nempty? (some f s))" "(empty? (load p))" "(nempty? (mail-read-timeout m 1))"
		"(nempty? (filter f s))" "(nempty? (get :x m))" "(nempty? s)"))
(assert-list-eq "style: a lock whose key is a call, read as (key timeout); not a name, a key and timeout, a string's"
	'("(1) style: (with-read-lock (second ...) body) reads the call as (key timeout): name the key first"
		"(2) style: (with-write-lock (cat ...) body) reads the call as (key timeout): name the key first")
	(tt-check "style" "(with-read-lock (second args) (f))" "(with-write-lock (cat a b) (f))"
		"(with-read-lock (file 60000000) (f))" "(with-write-lock (\qle/m\q t) (f))" "(with-read-lock path (f))"))
(assert-list-eq "style: a catch whose handler reads _, at its top and inside it; not one of %0, nor a _ of the form caught"
	'("(1) style: a (catch form handler)'s handler reads _: the error is %0, its text, and %1 to %7 its parts"
		"(2) style: a (catch form handler)'s handler reads _: the error is %0, its text, and %1 to %7 its parts")
	(tt-check "style" "(catch (f) (print _))" "(catch (f) (progn (g (str _)) :t))"
		"(catch (f) (progn (print %0) :t))" "(catch (ui-title-bar _ x) :t)"))
(assert-list-eq "style: an elem-get of 0, 1, 2 and -2; not of 3, -1, a name, nor of three"
	'("(1) style: (elem-get s 0) is (first s)" "(2) style: (elem-get s 1) is (second s)"
		"(3) style: (elem-get s 2) is (third s)" "(4) style: (elem-get s -2) is (last s)")
	(tt-check "style" "(elem-get a 0)" "(elem-get a 1)" "(elem-get a 2)" "(elem-get a -2)"
		"(elem-get a 3)" "(elem-get a -1)" "(elem-get a i)" "(elem-get a 0 b)"))
(assert-list-eq "style: a lambda that gives a function of the system its args in order and no more, short and long, ! too; not one that gives another order, fewer, the same twice or more, nor of a macro"
	'("(1) style: (# (print %0)) is (const print), or print where it is a local"
		"(2) style: (# (list %0 %1)) is (const list), or list where it is a local"
		"(3) style: (# (!)) is (const !), or ! where it is a local"
		"(4) style: (lambda (x) (str x)) is (const str), or str where it is a local"
		"(5) style: (lambda (a b) (list a b)) is (const list), or list where it is a local")
	(tt-check "style" "(each (# (print %0)) l)" "(map (# (list %0 %1)) a b)" "(map! (# (!)) '() 0 3)"
		"(map (lambda (x) (str x)) l)" "(map (lambda (a b) (list a b)) a b)"
		"(map (lambda (a b) (list b a)) a b)" "(map (lambda (a &ignore) (str a)) a b)"
		"(map (lambda (x) (str x x)) l)" "(each (# (prin %0 \q \q)) l)" "(map (lambda (x) (inc x)) l)"))
(assert-list-eq "and they are the same thing: what each gives, with every test so, with one not, and with the form :nil"
	'((3 3 3) (:nil :nil :nil) (:nil :nil :nil) (:nil :nil :nil))
	;check off, the forms themselves are what is tried
	(map (lambda ((a b x)) (list (when (and a b) x) (if (and a b) x) (and a b x))) '((1 2 3) (:nil 2 3) (1 :nil 3) (1 2 :nil))))
;why the two are told apart: an (ifn) with no else is not an (if) of a (not) with none
(assert-list-eq "an (ifn) with an else is the (if) of a (not); with none it gives its test, the (if) gave :nil, as an (unless) does"
	'(1 2 1 2 7 :nil :nil)
	;check off, the forms themselves are what is tried
	(list (ifn :nil 1 2) (ifn 7 1 2) (if (not :nil) 1 2) (if (not 7) 1 2) (ifn 7 1) (if (not 7) 1) (unless 7 1)))
(assert-list-eq "doc: a comment of another name, or of more or fewer things than it takes; a list or a choice is one thing, a rest may be named"
	'("(2) doc: says (h ...), this is (g ...)" "(5) doc: (k) is said to take 1, it takes 2" "(8) doc: (m) is said to take 3, it takes 2")
	(tt-check "doc" "(defun g (a b &optional c)" "	; (h a b [c]) -> x" "	1)" "(defun k (a b)" "	; (k a) -> x" "	1)"
		"(defun m (a b)" "	; (m a b c) -> x" "	1)" "(defun n (a &rest b)" "	; (n a b c) -> x" "	1)"
		"(defun o (a)" "	; (o (x y) | z) -> x" "	1)" "(defmacro p (a &optional b)" "	; (p a [b]) -> x" "	1)"))
(assert-list-eq "enum: a field named size"
	'("(2) enum: a field named size is the (enums)'s own count of its fields")
	(tt-check "enum" "(enums +x 0" "	(enum a size b))" "(enums +y 0 (enum a sizes b))"))
(assert-list-eq "capture: a function given to another of the file that uses a name the other has as a parameter, called or not; not one of its own, nor one the other has not"
	'("(5) capture: visit in the function given to (walk) is a name of (walk), it is that one it has"
		"(9) capture: name in the function given to (walk) is a name of (walk), it is that one it has")
	(tt-check "capture" "(defun walk (name visit) (visit name))" "(defun fold (name step)" "	(walk name (lambda (x) (step x))))"
		"(defun fold2 (name visit)" "	(walk name (lambda (x) (visit x))))" "(defun fold3 (thing step)"
		"	(walk thing (lambda (name) (defq visit 1) (list name visit step))))" "(defun fold4 (thing)"
		"	(walk thing (# (cat %0 name))))" "(defun fold5 (thing)" "	(walk thing (lambda (x) (list x))))"))
(assert-list-eq "capture: and a name the other makes with a (defq) of its own; not one made in a function inside it"
	'("(4) capture: said in the function given to (runner) is a name of (runner), it is that one it has")
	(tt-check "capture" "(defun runner (name say)" "	(defq said (list)) (each (lambda (x) (defq inner 1) x) said) (say 1))"
		"(defun user1 ()" "	(runner 1 (lambda (line) (push said line))))" "(defun user2 ()" "	(runner 1 (lambda (line) (list inner line))))"))
(assert-list-eq "held: a stdio made and not kept in a name"
	'("(1) held: a (create-stdio) that is not kept in a name is let go of at once, (defq stdio (create-stdio))"
		"(4) held: a (create-stdio) that is not kept in a name is let go of at once, (defq stdio (create-stdio))")
	(tt-check "held" "(when (create-stdio) (print 1))" "(when (defq stdio (create-stdio)) (print 1))"
		"(when (and (defq stdio (create-stdio)) (defq args 1)) 1)" "(if (and x (create-stdio)) 1)"))
(assert-list-eq "cut: a (str ) cut to a number written there; not to a length worked out, nor from other than 0"
	'("(1) cut: a (str ) cut to 200 is an error if it is shorter, (min 200 (length s))")
	(tt-check "cut" "(prin (slice (str _) 0 200))" "(slice (defq t (str _)) 0 (min 200 (length t)))"
		"(slice (str x) 2 5)" "(slice s 0 8)"))
(assert-list-eq "width: (char) of a width written there of more than 8, or 0; not one of 1 to 8, nor a name"
	'("(1) width: (char x 32) makes no more than 8 bytes, of 1 to 8" "(2) width: (char x 0) makes no more than 8 bytes, of 1 to 8")
	(tt-check "width" "(defq z (char 0 32) a (char 0 8))" "(char 1 0)" "(char 0 +long_size)" "(char c)"))
(assert-list-eq "made: a + name given a list made as it runs; not a quoted one, nor a number, nor a name of *stars*"
	'("(1) made: +scenes is a list made by (map), put in as a form where it is used, make it a *name*")
	(tt-check "made" "(defq +scenes (map (const first) (scene-list)) +size 4)" "(defq +ok ''(1 2) *scenes* (map f l) +quoted (list quote l) +name (cat a b))"))
(assert-list-eq "inner: (const f) of a function made inside another; not of one at the top"
	'("(3) inner: pass is made inside a function, it is not there as the file is read, (const) has nothing to take")
	(tt-check "inner" "(defun outer ()" "	(defun pass (x) x)" "	(each (const pass) l))" "(defun top (x) x)" "(each (const top) l)"))
(assert-list-eq "eqlist: eql or nql of a quoted list with a str or a list in it; not one of numbers or symbols, an empty one, nor a symbol"
	'("(1) eqlist: (eql) of a quoted list with a str or a list in it, those are never the same objects as another's, compare (str ) of each"
		"(2) eqlist: (nql) of a quoted list with a str or a list in it, those are never the same objects as another's, compare (str ) of each")
	(tt-check "eqlist" "(eql got '(({monday} 2)))" "(nql got '({a}))" "(eql got '(2 0))" "(eql got '(a :b))" "(eql got '())" "(eql got 'a)"))
(assert-list-eq "index: (elem-get x (!)) in an iterator's function; not of one it makes, nor one whose length it looks at, nor (inc (!)), and of a nested one its own; a quoted table written with its '"
	'("(1) index: (elem-get bs (!)) in the function of (each), give bs to it beside the others, (each (lambda (... e) ...) ... bs)"
		"(5) index: (elem-get bs (!)) in the function of (each), give bs to it beside the others, (each (lambda (... e) ...) ... bs)"
		"(6) index: (elem-get '(:d7 :d8) (!)) in the function of (each), give '(:d7 :d8) to it beside the others, (each (lambda (... e) ...) ... '(:d7 :d8))")
	(tt-check "index" "(each (lambda (a) (print (elem-get bs (!)))) as)" "(each (lambda (a) (defq ev (g a)) (elem-get ev (!))) as)"
		"(each (# (and (< (!) (length bs)) (elem-get bs (!)))) as)" "(map (# (+ %0 (elem-get bs (inc (!))))) as)"
		"(each (# (each (# (elem-get bs (!))) cs)) as)" "(each (lambda ((a b)) (defq to (elem-get '(:d7 :d8) (!))) (list a b to)) as)"))
(assert-list-eq "collect: (defq out (list)) then an (each) to (push out x); not to a list with things in it, nor a push of two"
	'("(3) collect: (defq out (list)) then (each) to (push out x), it is (defq out (map ... as))")
	(tt-check "collect" "(defun f (as)" "	(defq out (list))" "	(each (# (push out (g %0))) as)" "	(defq todo (list 1))"
		"	(each (# (push todo %0)) as)" "	(defq o2 (list))" "	(each (# (push o2 %0 %0)) as))"))
;a .vp file of its own, the names of the others' (defq)s are what it is checked against
(defq tt_vp "tests/scratch/tmp_check_test.vp" tt_said (list))
(save (cat "(defq +ae_ctr 0 +tt_own 8)" tt_lf) tt_vp)
(pipe-run (cat "check -c vpname " tt_vp) (# (push tt_said %0)))
(pii-remove tt_vp)
(assert-list-eq "vpname: a + name of a .vp file's (defq) another .vp file's (defq) gives too; not one of its own alone"
	'("(1) vpname: +ae_ctr is given by a (defq) in lib/crypto/lisp.vp as well: read by the one assembler task the second is of the first's value, give it a prefix of this file's own")
	(map (# (slice %0 (inc (length tt_vp)) -1)) (filter (const nempty?) (split (join tt_said "") tt_lf))))
;a .shader file, of a language of its own: with every check asked for only
;its numbers and its brackets are looked at, nothing that is of Lisp
(defq tt_shader "tests/scratch/tmp_check_test.shader" tt_said (list))
(save (cat "(max p 0.0000001)" tt_lf "(vec3 -0.57735 0.5 1.25000)" tt_lf "(* dx {0.00000000000000000001})" tt_lf
	"(if a b (progn (n2d 0.0001)))" tt_lf) tt_shader)
(pipe-run (cat "check " tt_shader) (# (push tt_said %0)))
(pii-remove tt_shader)
(assert-list-eq "places: a shader's number of more than 4 places; not one of 4, a 0 on its end, a str, nor what is of Lisp"
	'("(1) places: 0.0000001 has more than 4 places, a shader's number is rounded to 4, write it as a str"
		"(2) places: -0.57735 has more than 4 places, a shader's number is rounded to 4, write it as a str")
	(map (# (slice %0 (inc (length tt_shader)) -1)) (filter (const nempty?) (split (join tt_said "") tt_lf))))
(assert-list-eq "places: not asked of Lisp, where a number of more places is a fixed"
	'() (tt-check "places" "(n2d 0.57735)"))
(save (cat "(cond ((< kind 1.5) a) ((and (> kind 1.5) (< kind 2.5)) b))" tt_lf "(if (> other 3.5) a)" tt_lf
	"(if (< (:x p) 1.5) a (if (< (:x p) 2.5) b))" tt_lf "(if (> k 0.5) (< k 1.5))" tt_lf) tt_shader)
(setq tt_said (list))
(pipe-run (cat "check -c halves " tt_shader) (# (push tt_said %0)))
(pii-remove tt_shader)
(assert-list-eq "halves: a shader's name held against two halves is a kind by its number; not one half, a part of a vector, nor 0.5 and one more"
	'("(1) halves: kind and 1.5" "(1) halves: kind and 1.5" "(1) halves: kind and 2.5")
	(sort (map (# (first (split (slice %0 (inc (length tt_shader)) -1) ","))) (filter (const nempty?) (split (join tt_said "") tt_lf)))))
(save (cat "(stream-seek s 0 0)" tt_lf "(stream-seek s 0 +from_end)" tt_lf "(stream-seek s 0 whence)" tt_lf
	"(file-stream file 1)" tt_lf "(file-stream file)" tt_lf "(host-new? 6)" tt_lf "(host-new? 1000)" tt_lf "(bits? way +open_down)" tt_lf "(bits? way 2)" tt_lf) tt_file)
(setq tt_said (list))
(pipe-run (cat "check -c coded " tt_file) (# (push tt_said %0)))
(pii-remove tt_file)
(assert-list-eq "coded: a number where a call takes a code that has a name; not its name, nor a var"
	'("(1) coded: 0 given to (stream-seek) is one of +from" "(4) coded: 1 given to (file-stream) is one of +file_open"
		"(6) coded: 6 given to (host-new?) is one of +host_can" "(9) coded: 2 given to (bits?) is one of a (bits)")
	(map (# (slice %0 (inc (length tt_file)) -1)) (filter (const nempty?) (split (join tt_said "") tt_lf))))
(save (cat "(scatter (Fmap) (code {a}) one (code {b}) two (code {a}) three)" tt_lf "(scatter (Fmap) +a +b +b +a)" tt_lf) tt_file)
(setq tt_said (list))
(pipe-run (cat "check -c twice " tt_file) (# (push tt_said %0)))
(pii-remove tt_file)
(assert-list-eq "twice: a key a map is made with two times; not a value that is a key"
	'("(1) twice: code {a} is a key of this map already, only the last is had by it")
	(map (# (slice %0 (inc (length tt_file)) -1)) (filter (const nempty?) (split (join tt_said "") tt_lf))))
(assert-list-eq "time: whole seconds as microseconds, where a time is given or held against the time now, and a bare 1000000 of a sum; not of what may be no time, a part of a second, nor one written so"
	'("(1) time: 5000000 is (* 5 +second), of root.inc" "(2) time: 1000000 is +second, of root.inc"
		"(3) time: 30000000 is (* 30 +second), of root.inc" "(4) time: 2000000 is (* 2 +second), of root.inc"
		"(5) time: 1000000 is +second, of root.inc")
	(tt-check "time" "(task-sleep 5000000)" "(mail-read-timeout m 1000000)" "(while (< (- (pii-time) t0) 30000000) (task-sleep 1500000))"
		"(defq until (+ (pii-time) 2000000))" "(/ (- now t0) 1000000)" "(defq ids 1000000 far (+ n 1000000) k (* n 2000000))"
		"(task-sleep (* 5 +second))" "(task-sleep 0)"))
(assert-list-eq "fields: two or more of the one record side by side, each to its field's name; not one, of two records or two sets, by another name, apart, nor in a (setq)"
	'("(1) fields: fields of the one record: (enum-bind +car car s v)"
		"(2) fields: fields of the one record: (enum-bind +nn_layer l bias size at)")
	(tt-check "fields" "(defq i 0 s (elem-get car +car_s) v (elem-get car +car_v) j 1)"
		"(defq bias (elem-get l +nn_layer_bias) size (elem-get l +nn_layer_size) at (elem-get l +nn_layer_at))"
		"(defq s (elem-get car +car_s) speed (elem-get car +car_v))" "(defq s (elem-get a +car_s) v (elem-get b +car_v))"
		"(defq s (elem-get a +car_s) v (elem-get a +bus_v))" "(defq s (elem-get a +car_s) i 0 v (elem-get a +car_v))"
		"(setq s (elem-get a +car_s) v (elem-get a +car_v))"))
(assert-list-eq "early:a + constant that is a quoted list used in the (defq) that makes it, in a function there too; not in a later (defq), nor a number"
	'("(1) early: +tt is used in the (defq) that makes it, where it is not yet a constant, use it in a later (defq)"
		"(2) early: +tt is used in the (defq) that makes it, where it is not yet a constant, use it in a later (defq)")
	(tt-check "early" "(defq +tt ''((1) (2) (3)) m (map (lambda (x) :nil) +tt)" "	f (lambda () (length +tt)))"
		"(defq +ok ''((1) (2)) n 5)" "(defq m2 (length +ok) +num 5 k (* +num 2))"))
(assert-list-eq "args: a (# ) with a %n missing, whatever it is given to, and not one with them all or none"
	'("(1) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)"
		"(2) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)")
	(tt-check "args" "(f (# (g %1)))" "(f (# (g %0 %2)))" "(f (# (g %0 %1)))" "(f (# (g)))"))
(assert-list-eq "args: a (# ) with no %0 given to what calls it with something, an inner (# )'s %0 not its; not one with a %0, nor a lambda, nor one with a part put in, nor (each!) of no sequences; the :each of a map too"
	'("(1) args: a (# ) with no %0 in it takes nothing, and (map) calls it with something, (lambda (x) ...)"
		"(2) args: a (# ) with no %0 in it takes nothing, and (. :each) calls it with something, (lambda (x) ...)"
		"(3) args: a (# ) with no %0 in it takes nothing, and (each!) calls it with something, (lambda (x) ...)"
		"(4) args: a (# ) with no %0 in it takes nothing, and (sort) calls it with something, (lambda (x) ...)"
		"(9) args: a (# ) with no %0 in it takes nothing, and (filter) calls it with something, (lambda (x) ...)")
	(tt-check "args" "(map (# (<< 1 (!))) slots)" "(. m :each (# (print 1)))" "(each! (# (f)) (list a b))" "(sort l (# 0))"
		"(map (# (inc %0)) slots)" "(map (lambda (x) 1) slots)" "(defmacro m (p) `(each (# (f ,p)) s))"
		"(each! (# (f)) '() 0 9)" "(filter (# (g (# %0))) l)" "(f (# (g)))"))
(assert-list-eq "args: a (# ) of so many %n given to what calls it with another number: (reduce) two, (map) one a sequence, (each!) one a sequence of its list, %1 alone one; not when it matches, nor an inner (# )'s %n, nor an :each, a map's two and a set's one, nor (filter!)"
	'("(1) args: a (# ) of 1 %n takes 1, and (reduce) calls it with 2, (lambda (x y) ...)"
		"(2) args: a (# ) of 2 %n takes 2, and (map) calls it with 1, (lambda (x) ...)"
		"(3) args: a (# ) of 1 %n takes 1, and (each!) calls it with 2, (lambda (x y) ...)"
		"(10) args: a (# ) of 1 %n takes 1, and (reduce) calls it with 2, (lambda (x y) ...)"
		"(10) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)"
		"(11) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)")
	(tt-check "args" "(reduce (# (push %0 1)) l (list))" "(map (# (+ %0 %1)) a)" "(each! (# (g %0)) (list a b) 0 3)"
		"(reduce (# (push %0 %1)) l (list))" "(map (# (+ %0 %1)) a b)" "(sort l (# (- %0 %1)))"
		"(map (# (reduce (# (+ %0 %1)) %0 0)) l)" "(. s :each (# (h %0)))" "(filter! (# (> %0 2)) (list 1 2 3 4))"
		"(reduce (# (push out %1)) l (list))" "(map (# (f %1)) a)"))
;&ignore ends a list of names, in a list inside one too; a list of
;parameters whose first name is a macro is a call of it; () given to a
;function is run, and calls nothing. Not () given to a macro, nor a macro's
;name later in a list, nor (lambda () ...)
(assert-list-eq "ignore, param and empty: in a list in the parameters too, a macro first, () to a function"
	'("(1) ignore: names after &ignore are never bound, it ends the list; & takes one thing and binds nothing"
		"(2) param: bits first in a list of parameters is the name of a macro of the system, the list is taken as a call of it"
		"(3) empty: () given to (list) is run, and calls nothing: (list) or '()")
	(tt-check "ignore,param,empty" "(each (lambda (k (a &ignore b)) b) x)" "(defun f (bits) bits)" "(list () x)"
		"(lambda (x (y z when)) z)" "(ui-window w ())" "(lambda () 1)" "(list (list) '())"))
;a call of what nothing names: not of a function of the file, made later
;in it, nor a parameter that is a function, nor a name a macro makes, nor
;a clause of a cond or a binding of a let, which are no calls
(assert-list-eq "unbound: a call of nothing, in a cond and a let too; not what the file, a parameter or a macro names"
	'("(1) unbound: no-such is called, and is no function or macro of the system, of this file, or of what it imports"
		"(3) unbound: nor-this is called, and is no function or macro of the system, of this file, or of what it imports"
		"(4) unbound: nor-that is called, and is no function or macro of the system, of this file, or of what it imports")
	(tt-check "unbound" "(defun f (x fn) (no-such x) (later x) (fn x))" "(defun later (x) x)"
		"(defun g (x) (cond (x (nor-this x)) ((> x 1) 2)))" "(defun h (x) (let ((a 1)) (nor-that a)))"
		"(defmacro gen (n) `(defun ,(sym (cat \qmade-\q n)) () 1))" "(defun k () (made-one))"))
(assert-list-eq "unbound: what a raise names, a field and a pair, called in a method; not a call of nothing beside it"
	'("(3) unbound: nor-this is called, and is no function or macro of the system, of this file, or of what it imports")
	(tt-check "unbound" "(defun f (this)" "	(raise :noise (fold (get :f this)))"
		"	(noise (fold (nor-this 1))))"))
(assert-list-eq "past: an inc of an rfind, as it is and in an ifn; not an inc of a find"
	'("(1) past: (inc) of an (rfind), which gives the place after what it found already"
		"(2) past: (inc) of an (rfind), which gives the place after what it found already")
	(tt-check "past" "(slice p 0 (inc (rfind \q/\q p)))" "(slice p 0 (inc (ifn (rfind \q/\q p) -1)))" "(inc (find x s))"))
(assert-list-eq "shift: a logical shift of a difference; not a signed one, nor of a sum"
	'("(1) shift: (>>) of a difference, a logical shift: one less than 0 is made large, (>>>) shifts it signed")
	(tt-check "shift" "(>> (- psd m) 5)" "(>>> (- psd m) 5)" "(>> (+ a b) 1)"))
(assert-list-eq "def: a method of what def or set gives; not a def of what a method gives"
	'("(1) def: a method of what (def) gives, the last value it set, not the env: (def (. env :method) ...)"
		"(2) def: a method of what (set) gives, the last value it set, not the env: (def (. env :method) ...)")
	(tt-check "def" "(. (def v :paper 1) :dirty)" "(. (set v :value 2) :dirty)" "(def (. v :dirty) :paper 1)"))
(assert-list-eq "char: of a code, of a +char_ name and of one with no escape, each the char it is; not of a variable"
	'("(1) char: (ascii-char 10) is a char, write it \q\\n\q"
		"(2) char: (ascii-char +char_tab) is a char, write it \q\\t\q"
		"(3) char: (ascii-char 4) is a char, write it \q\\x04\q"
		"(4) char: (ascii-char 65) is a char, write it \qA\q")
	(tt-check "char" "(ascii-char 10)" "(ascii-char +char_tab)" "(ascii-char 4)" "(ascii-char 65)" "(ascii-char x)"))
(assert-list-eq "kind: a number of another kind than the vector's, of a maker, and of what is put in one made there or by a name"
	'("(1) kind: 1 is a num, and a fixeds is of a fixed each: it is put in by its bits, as it is"
		"(2) kind: 1.5 is a fixed, and a nums is of a num each: it is put in by its bits, as it is"
		"(3) kind: (n2q x) is a fixed, and an ints is of a num each: it is put in by its bits, as it is"
		"(4) kind: +float_1 is a float, and a doubles is of a double each: it is put in by its bits, as it is"
		"(5) kind: 1.0 is a fixed, and a doubles is of a double each: it is put in by its bits, as it is"
		"(6) kind: 5 is a num, and a path is of a fixed each: it is put in by its bits, as it is"
		"(7) kind: 0.0 is a fixed, and a nums is of a num each: it is put in by its bits, as it is"
		"(9) kind: 7 is a num, and a fixeds is of a fixed each: it is put in by its bits, as it is"
		"(10) kind: 0.0 is a fixed, and a doubles is of a double each: it is put in by its bits, as it is"
		"(11) kind: -4607182418800017408 is a num, and a doubles is of a double each: it is put in by its bits, as it is")
	(tt-check "kind" "(fixeds 1 2.0)" "(nums 1.5 -2 x)" "(ints (n2q x))" "(doubles +float_1 +double_1 (const (n2d 3)))"
		"(defun f (x) (defq out (doubles)) (push out 1.0 x (n2d x)))" "(defun g () (defq o (cap 4 (path))) (elem-set o 0 5))"
		"(fill (nums) 3 0.0)" "(defq a (fixeds) b (fixeds))" "(defun h () (push a 7))"
		"(doubles 0.0)" "(doubles +double_0 -4607182418800017408)"))
(assert-list-eq "kind: not of a name that may be another thing, of what is not seen, nor of what is quoted" '()
	(tt-check "kind" "(defq a (fixeds) b (fixeds))" "(defun f (a) (push a 7))" "(defun g () (setq b x) (push b 7))"
		"(defun h () (push c 1.0) (fill (nums) 3 x) (cap 4 (fixeds)) '(fixeds 1))"))
(assert-list-eq "conv: of a number written there, anywhere, bare; in a const once, the library's where it has it, written so for n2i and n2q, a +name if 3 times; not a +name's value, quoted, nor of a variable"
	'("(1) conv: (n2d 60) is made each time it runs: (const (n2d 60)) where it is used once, a +name where it is used often"
		"(2) conv: (n2d 60) is made each time it runs: (const (n2d 60)) where it is used once, a +name where it is used often"
		"(2) conv: (const (n2d 3)) is the library's +double_3, lib/consts/numbers.inc"
		"(3) conv: (n2f -0.5) is the library's +float_-1/2, lib/consts/numbers.inc"
		"(4) conv: (n2q 2) is 2.0, write it so"
		"(5) conv: (n2i 7) is 7, write it so"
		"(5) conv: (const (n2d 0.25)) is the library's +double_1/4, lib/consts/numbers.inc"
		"(7) conv: (n2d 2) is the library's +double_2, lib/consts/numbers.inc"
		"(8) conv: (const (n2d 33)) 3 times: a +name in a defq, of the file, the app or the library as far as it is used")
	(tt-check "conv" "(defq a (n2d 60))" "(defun f (x) (+ x (n2d 60) (const (n2d 3)) (const (/ (n2d 1) (n2d 3))) (n2d x)))"
		"(each (lambda (v) (* v (n2f -0.5))) l)" "(map (# (* %0 (n2q 2))) l)"
		"(defun h (x) (* x (const (n2d 0.25)) (n2i 7)))" "(defun g () '((n2d 5)))"
		"(defq +b (n2d 60) +c (list (n2d 61)) c (n2d 2))" "(defun k () (* (const (n2d 34)) (const (n2d 33))))"
		"(defun m () (+ (const (n2d 33)) (const (n2d 33))))"))
;(relies), where a function goes by more than is declared of what it calls:
;a function made up, as an assembled one is left. It calls :sys_mem :alloc,
;which takes :r0, gives :r0 and :r1 and is declared to trash :r0 to :r2,
;and then reads :r1, which it was given, :r2, which it was not, and :r3,
;which is not trashed
(defq tt_probe "obj/vp/tests/scratch_relies_probe")
(save (cat "(\qtests/scratch_relies_probe\q" tt_lf "((label '_0)" tt_lf "(long -1)" tt_lf "(short _9 _1 _6 _8 4096)" tt_lf
		"(label '_1)" tt_lf "(cpy-cr 8 :r0)" tt_lf "(cpy-cr 5 :r2)" tt_lf "(cpy-cr 6 :r3)" tt_lf
		"(call-p _7)" tt_lf "(add-rr :r1 :r0)" tt_lf "(add-rr :r2 :r0)" tt_lf "(add-rr :r3 :r0)" tt_lf
		"(xor-rr :r4 :r4)" tt_lf "(ret)" tt_lf
		"(label '_6)" tt_lf "(label '_7)" tt_lf "(long (- _8 *pc*))" tt_lf
		"(label '_8)" tt_lf "(string \qsys/mem/alloc\q)" tt_lf "(byte 0)" tt_lf "(label '_9))" tt_lf ")" tt_lf) tt_probe)
(defq tt_said (list))
(defun tt-said (name ok)
	;the classes are read under a lock, which another test may hold too long:
	;then the check is skipped, said so, not passed. If it is not said, what
	;was said is what the failure shows: it failed the once on the Pi, in a
	;run of every test, and what it said was not kept
	(if (found? (join tt_said "") "The classes could not be read")
		(test-skip name "the classes could not be read")
		(assert-eq name "said" (if ok "said" (cat "not said: " (join tt_said " | "))))))
(pipe-run "relies -v tests/scratch_relies_probe" (# (push tt_said %0)))
(tt-said "relies: a register read after a call declared to trash it and not give it is said; not one it gives, one it leaves, nor one made 0 by itself"
	(found? (join tt_said "") "tests/scratch_relies_probe (4): after sys/mem/alloc, :r2"))
(pii-remove tt_probe)
;(trace -l), the stack: what a function puts on it lies end to end,
;docs/vm/vp_vm.md, and may be taken back in any grouping, but not more than
;was put on, nor left on as it returns. A function made up that pushes two,
;takes them back with one free, allocs 16 and frees 8, and returns
(defq tt_probe "obj/vp/tests/scratch_stack_probe")
(save (cat "(\qtests/scratch_stack_probe\q" tt_lf "((label '_0)" tt_lf "(long -1)" tt_lf "(short _9 _1 _6 _8 4096)" tt_lf
		"(label '_1)" tt_lf "(push :r1 :r3)" tt_lf "(free 16)" tt_lf
		"(alloc 16)" tt_lf "(free 8)" tt_lf "(ret)" tt_lf
		"(label '_6)" tt_lf "(label '_7)" tt_lf "(label '_8)" tt_lf "(label '_9))" tt_lf ")" tt_lf) tt_probe)
(setq tt_said (list))
(pipe-run "trace -l tests/scratch_stack_probe" (# (push tt_said %0)))
(tt-said "trace: two pushes taken back by one free are not said, what is left on as it returns is"
	(found? (join tt_said "") "Stack in tests/scratch_stack_probe: leaves with 8 still on the stack"))
(pii-remove tt_probe)
;(trace -i), the registers of each op: a single's op names singles, :fN,
;a double's doubles, :dN, and a convert of one to the other one of each,
;as the assembler gave them. A function made up of three of them not so
;and one so
(defq tt_probe "obj/vp/tests/scratch_width_probe")
(save (cat "(\qtests/scratch_width_probe\q" tt_lf "((label '_0)" tt_lf "(long -1)" tt_lf "(short _9 _1 _6 _8 4096)" tt_lf
		"(label '_1)" tt_lf "(add-dd :f1 :d0)" tt_lf "(mul-ff :f1 :d0)" tt_lf "(cvt-fd :d1 :d0)" tt_lf
		"(cvt-fd :f1 :d0)" tt_lf "(ret)" tt_lf
		"(label '_6)" tt_lf "(label '_7)" tt_lf "(label '_8)" tt_lf "(label '_9))" tt_lf ")" tt_lf) tt_probe)
(setq tt_said (list))
(pipe-run "trace -i tests/scratch_width_probe" (# (push tt_said %0)))
(assert-list-eq "trace -i: a single's register to a double's op, a double's to a single's, and a convert's of the wrong width are said, not the right one"
	'(3 :nil)
	(progn (defq tt_lines (split (join tt_said "") "\n"))
		(list (reduce (# (if (found? %1 "INTEGRITY ERROR") (inc %0) %0)) tt_lines 0)
			(some (# (found? %0 "(cvt-fd :f1 :d0)")) tt_lines))))
(pii-remove tt_probe)
;(relies -s), the other way round: a register put by round a call that
;leaves it. A function made up that pushes :r1 and :r3 round :sys_mem
;:alloc, which trashes :r0 to :r2 and gives :r0 and :r1: :r3 is put by
;for nothing, :r1 is not
(defq tt_probe "obj/vp/tests/scratch_saves_probe")
(save (cat "(\qtests/scratch_saves_probe\q" tt_lf "((label '_0)" tt_lf "(long -1)" tt_lf "(short _9 _1 _6 _8 4096)" tt_lf
		"(label '_1)" tt_lf "(cpy-cr 8 :r0)" tt_lf "(push :r1 :r3)" tt_lf
		"(call-p _7)" tt_lf "(pop :r1 :r3)" tt_lf "(add-rr :r3 :r0)" tt_lf "(ret)" tt_lf
		"(label '_6)" tt_lf "(label '_7)" tt_lf "(long (- _8 *pc*))" tt_lf
		"(label '_8)" tt_lf "(string \qsys/mem/alloc\q)" tt_lf "(byte 0)" tt_lf "(label '_9))" tt_lf ")" tt_lf) tt_probe)
(setq tt_said (list))
(pipe-run "relies -s -q tests/scratch_saves_probe" (# (push tt_said %0)))
(tt-said "relies -s: a register pushed round a call that leaves it is said, and not one the call gives"
	(and (found? (join tt_said "") "round sys/mem/alloc, :r3, put by") (not (found? (join tt_said "") ":r1"))))
(pii-remove tt_probe)
(assert-list-eq "bracket: more opened than closed, and more closed than opened; not one in a str or a comment"
	'("(1) bracket: 1 not closed by the end of the file")
	(tt-check "bracket" "(defq a (list 1 2)" "{a ) str} ;a ) comment"))
(assert-list-eq "bracket: one that closes nothing"
	'("(1) bracket: 2 that close nothing")
	(tt-check "bracket" "(defq a 1))" "(defq b 2))"))
(assert-list-eq "bracket: a file that is whole, nothing"
	'()
	(tt-check "bracket" "(defq a (list 1 2))" "(defun f (x)" "	(+ x 1))"))
(assert-list-eq "stray: a name at the top of a file that is in no form; not a quoted one, nor a form, a number or a str"
	'("(2) stray: a name by itself at the top of the file, from, was a form closed before its end ?"
		"(3) stray: a name by itself at the top of the file, to, was a form closed before its end ?")
	(tt-check "stray" "(defq has (map f has))" "	from (max 0 a)" "	to (min b c))" "(defq x 1)" "'quoted" "42" "{a str}"))
(assert-list-eq "nothing is said of a line with a comment that begins ;check off, nor of the line after one"
	'("(3) style: a (cond) of one clause")
	(tt-check "style" "(cond ((a) b)) ;check off, tried on purpose" "(cond ((a) b))" "(cond ((a) b))"))
(assert-list-eq "all the checks are run when none are named"
	'("(1) progn: a (progn) round the else of an (if)" "(2) zero: 0.000001 is too small for a fixed, it is 0"
		"(2) conv: (n2d 0.000001) is made each time it runs: (const (n2d 0.000001)) where it is used once, a +name where it is used often")
	(progn (save (cat "(if a b (progn c))" tt_lf "(n2d 0.000001)" tt_lf) tt_file)
		(defq tt_said (list))
		(pipe-run (cat "check " tt_file) (# (push tt_said %0)))
		(map (# (slice %0 (inc (length tt_file)) -1)) (filter (const nempty?) (split (join tt_said "") tt_lf)))))
(pipe-run (cat "rm " tt_file) (lambda (&ignore) :nil))

