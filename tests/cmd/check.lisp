(report-header "check: what can be seen to be wrong from the source, a rule at a time")

(defq cc_file "tests/scratch/tmp_check_test.lisp" cc_lf "\n")
(defun cc-check (checks &rest lines)
	;what check says of a file of these lines, each line it says less the name of the file
	(save (apply (const cat) (map (# (cat %0 cc_lf)) lines)) cc_file)
	(defq said (list))
	(pipe-run (cat "check -c " checks " " cc_file) (# (push said %0)))
	(map (# (slice %0 (inc (length cc_file)) -1)) (filter (const nempty?) (split (join said "") cc_lf))))
;a file given by another its names is known by its path from the root,
;./ before it or not: service/gui's are given the system's and the GUI's
(defq cc_dot (list))
(pipe-run "check -c unbound ./service/gui/app_impl.lisp" (# (push cc_dot %0)))
(assert-eq "check of a path with ./ before it knows what the file is given" ""
	(join cc_dot ""))
;check never stops: a quoted thing, which forms-of makes a node of its own,
;in each place of each form a rule looks at, given to every check at once,
;at the top of a function and in the function of an iterator; what it
;finds may be anything, but never a fault of its own
(defq cc_heads '("each" "map" "some" "every" "notany" "filter" "reduce" "each!" "map!" "some!" "reduce!"
		"slice" "rest" "most" "reverse" "elem-get" "char" "cat" "defq" "setq" "bind" "and" "or" "cond"
		"if" "ifn" "when" "unless" "length" "list" "str" "find" "push" "getf" "setf" "lambda" "#" "const"
		"eql" "nql" "split" "join" "apply" "times" "while" "progn" "max" "min")
	cc_quoted '("'(1 2)" "'x" "`(a ,b ~c)" "'(:d7 :d8 :d9)" "'((1 2) 3)"))
(defq cc_lines (list "(defun cc-f (x xs)")
	;and each of those inside a part or a form of one, as what a head is given
	cc_parts '("slice" "rest" "most" "reverse" "elem-get" "length" "cat" "list"))
(each (lambda (head)
		(each (lambda (q)
				(push cc_lines (cat "	(" head " " q " " q " " q ")")
					(cat "	(each (lambda ((a b)) (" head " " q " (elem-get " q " (!)) a)) xs)"))
				(each (lambda (part)
						(defq p (cat "(" part " " q " 0 1)"))
						(push cc_lines (cat "	(" head " f " p " " p ")")))
					cc_parts))
			cc_quoted))
	cc_heads)
;and last a line it always finds something wrong with, so it is seen to
;have gone to the end of the file: a check that stopped says nothing more
(push cc_lines "	x)" "(if cc_a cc_b (progn cc_c cc_d))")
(save (apply (const cat) (map (# (cat %0 cc_lf)) cc_lines)) cc_file)
(defq cc_said (list))
(pipe-run (cat "check " cc_file) (# (push cc_said %0)))
(setq cc_said (split (join cc_said "") cc_lf))
(assert-list-eq "check never stops: quoted things in every place, every check, no fault"
	'() (filter (# (starts-with (cat cc_file " (0) fault:") %0)) cc_said))
(assert-true "and it goes to the end of the file"
	(find (cat cc_file " (" (str (length cc_lines)) ") progn: a (progn) round the else of an (if)") cc_said))
;a quote before a form is not a form, and what it quotes is code being
;made, not a (progn) that is run: (if tst `(progn ~body)) has no else at all
;a (progn) that is all the body of a (defun), a (defmacro) or a (lambda) is
;as much one as the body of a (when): not of a (# ), whose body is one form
;and may need a progn, one after a body form, nor a quoted one
(assert-list-eq "progn: round the else of an if and of an ifn, and all of the body of a when; not the first form of an if, nor one in a string or a comment; a quoted one is not said, one after a quoted thing is, and nothing inside a quoted form; all the body of a (defun), a (defmacro) or a (lambda); not of a (# ), one after a body form, nor a quoted one"
	'("(1) progn: a (progn) round the else of an (if)" "(4) progn: a (progn) round the else of an (ifn)"
		"(5) progn: a (progn) is all the body of a (when)" "(12) progn: a (progn) round the else of an (if)"
		"(15) progn: a (progn) is all the body of a (defun)" "(16) progn: a (progn) is all the body of a (defmacro)"
		"(17) progn: a (progn) is all the body of a (lambda)")
	(cc-check "progn" "(if a b (progn c d))" "(ifn a b" "	;note" "	(progn c))" "(when a (progn b c))"
		"(if a (progn b) c)" "(while x (progn y) z)" "{(if a b (progn c))}" ";(if a b (progn c))"
		"(if a `(progn ~e))" "(if a `(progn b) `(progn c))" "(if a b 'x (progn c))" "(when a `(progn ,b))"
		"(str `(if a b (progn c)))" "(defun f (x) (progn x x))" "(defmacro m (x) (progn x))"
		"(lambda (x) (progn x x))" "(# (progn %0 %0))" "(defun f (x) (progn x) x)" "(defmacro m (x) `(progn ,x))"))
;a name against its kind: callable code kebab-case, a variable snake_case; a
;class, an acronym, a flag letter or a VP function's path is no fault, nor a
;(defq) or (setq) given a callable, which is kebab-case. A (defq) of pairs is
;gone over at the names alone, the odd places, each with the value after it
(assert-list-eq "names: a _ in the name of a (defun), a - in a parameter or in a name a (defq) or (setq) makes, camelCase; not kebab-case, a snake_case parameter, a class, an acronym, a flag letter, a (defq) or (setq) of a callable, a VP function's path, &rest, a keysym, nor a camelCase value of a (defq)"
	'("(1) names: my_fn is the name of a callable with a _, only a variable has an _"
		"(2) names: a-b is a variable with a -, a variable is snake_case"
		"(3) names: row-count is a variable with a -, a variable is snake_case"
		"(4) names: my-var is a variable with a -, a variable is snake_case"
		"(5) names: the-count is a variable with a -, a variable is snake_case"
		"(6) names: +my-const is a variable with a -, a variable is snake_case"
		"(7) names: aValue is camelCase, a variable is snake_case, callable code kebab-case"
		"(8) names: rowCount is camelCase, a variable is snake_case, callable code kebab-case"
		"(9) names: b-c is a variable with a -, a variable is snake_case")
	(cc-check "names" "(defun my_fn (x) x)" "(defun f (a-b) a-b)" "(lambda (row-count) row-count)"
		"(defq my-var 1)" "(setq the-count 2)" "(defq +my-const 3)" "(defun f (aValue) aValue)" "(defq rowCount 0)"
		"(defq a 1 b-c 2)" "(defun my-fn (a_b) a_b)" "(defun Tween (x) x)" "(defun PNG-load (path) path)"
		"(defq opt_C 0)" "(defq slots-of (lambda (x) x))" "(defq f-g (# %0))" "(defq h-k some-fn)"
		"(defun class/array/get_cap ())" "(defun f (&rest xs) xs)" "(defq :key 1)" "(defq x someThing y 1)"))
(assert-list-eq "scan: a ( beginning a line inside a form that opens a head read at the top, and one at the top that files-scan looks for that does not begin its line; not one of another head, one in a string, nor a (defq) at the top not beginning its line"
	'("(2) scan: (defq) begins a line inside a form, (tree-read) of heads takes it for one at the top"
		"(7) scan: (import) at the top does not begin its line, (tree-read) of heads does not see it")
	(cc-check "scan" "(defun f ()" "(defq a 1)" "(bind '(x) y)" "	(print \q" "(defq b 2)\q)" "	a)"
		" (import \qx.inc\q)" "	(defq c 3)"))
(assert-list-eq "layout: an indent of spaces, a space after the tabs, a space or a tab at the end, of code and of a comment, and a carriage return; not a line begun or ended inside a string, nor a comment after code"
	'("(2) layout: indented by spaces, the tree indents with tabs"
		"(3) layout: a space in the indent after its tabs, the tree indents with tabs"
		"(4) layout: a space or a tab at the end of the line"
		"(5) layout: a space or a tab at the end of the line"
		"(9) layout: a space or a tab at the end of the line"
		"(10) layout: a carriage return, the tree's lines end with a line feed alone")
	(cc-check "layout" "(defun f ()" "  (print 1)" "\t (print 2)" "\t(print 3) " "\t(print 4)\t"
		"\t(print {a" "  b " "c}))" "; a comment " (cat "(print 5)" (char 13)) "(print 6) ; said"))
(save "(print 1)" cc_file)
(defq cc_said (list))
(pipe-run (cat "check -c layout " cc_file) (# (push cc_said %0)))
(assert-eq "layout: a file that does not end with a line feed"
	(cat cc_file " (1) layout: the file does not end with a line feed")
	(first (filter (const nempty?) (split (join cc_said "") cc_lf))))
;a name every task has, of root.inc, of what a desktop's apps share, a
;function and a constant; not a value, nor a name of its own
(assert-list-eq "override: a (defun) or a (defq) of a name that is had already" '("(1)" "(2)" "(3)")
	(map (# (first (split %0 " ")))
		(cc-check "override" "(defun reach (a) a)" "(defun app-canvas () 1)" "(defq my_a 1 +app_timer_rate 2)"
			"(defq my_b +double_1 my_c +app_timer_rate)" "(defun my-own (a) a)")))
(defq cc_doc "tests/scratch/tmp_check_test.md" cc_said (list))
(save (apply (const cat) (map (# (cat %0 cc_lf)) (list "# A heading" "*\tunder a heading" "" "Text."
		"*\tafter text" "\tits second line" "\t*\ta sub-item" "" "*\tspaced" "1. a number" "- a dash"
		"```" "*\tin code" "```" "*\tafter code" "**Bold** text"))) cc_doc)
(pipe-run (cat "check -c bullets " cc_doc) (# (push cc_said %0)))
(assert-list-eq "bullets: an item of a list, a sub-item, a number or a dash, after a line of text or code; not under a heading, after a blank line, in code, nor bold text"
	(map (# (cat "(" (str %0) ") bullets: an item of a list with no blank line before it, the tree's docs have one before each"))
		'(5 7 10 11 15))
	(map (# (slice %0 (inc (length cc_doc)) -1)) (filter (const nempty?) (split (join cc_said "") cc_lf))))
(pipe-run (cat "rm " cc_doc) (lambda (&ignore) :nil))
(assert-list-eq "class: a string of characters not in order, given where a class is looked up; one in order, one of one, and a (char-class) are not"
	(list "(2) class: \qba\q given to (bskip) is not in order, (char-class \qba\q)"
		"(5) class: \q ;\\t\q given to (trim) is not in order, (char-class \q ;\\t\q)")
	(cc-check "class" "(bskip \qab\q s 0)" "(bskip \qba\q s 0)"
		"(bfind c \qx\q)" "(split s (char-class \qba\q))"
		"(trim s \q ;\\t\q)"))
(assert-list-eq "zero: a number with a point that is 0 as a fixed, and is not written 0"
	'("(1) zero: 0.000001 is too small for a fixed, it is 0" "(3) zero: -0.000005 is too small for a fixed, it is 0")
	(cc-check "zero" "(n2d 0.000001)" "(+ 0.0 0.5 0.00002 100 0)" "(* x -0.000005)"))
(assert-list-eq "number: a number written with what is not a digit of its base, which the reader leaves out; hex, octal, binary, a point, a + name and a - name are not"
	'("(1) number: -1e9z is read as -1, the reader leaves out all from the first that is not a digit of its base"
		"(1) number: 1.5dd is read as 1.5, the reader leaves out all from the first that is not a digit of its base"
		"(3) number: 0xfg is read as 0xf, the reader leaves out all from the first that is not a digit of its base"
		"(4) number: 0b102 is read as 0b10, the reader leaves out all from the first that is not a digit of its base"
		"(5) number: 1.2.3 is read as 1.2, the reader leaves out all from the first that is not a digit of its base"
		"(6) number: 12ab is read as 12, the reader leaves out all from the first that is not a digit of its base")
	(cc-check "number" "(+ -1e9z 1.5dd)" "(+ 1e9 -1.5e-3f 1d 2.5q 1E+5 0nan 0xff 0XFF 0o17 0b101 1.5 -2.25 60 +double_1 -x)" "(+ 0xfg 1)"
		"(+ 0b102 1)" "(+ 1.2.3 1)" "(+ 12ab 1)"))
(assert-list-eq "shadow: a name of the system as a test of an and, an or, or a clause of a cond; not where it is given to a function"
	'("(1) shadow: first as a test of (and) is taken as the function of the system, not the variable"
		"(2) shadow: list as a test of (or) is taken as the function of the system, not the variable"
		"(3) shadow: cat as a test of (cond) is taken as the function of the system, not the variable")
	(cc-check "shadow" "(and first (> x 0))" "(or x list)" "(cond (cat 1) ((cat) 2) (mine 3))" "(if first 1 2)" "(and (first x) mine)"))
(assert-list-eq "const: a + name given a list of strings or of numbers quoted once; not one quoted twice, nor one that begins with a name"
	'("(1) const: +a is a list quoted once, ''(...)" "(4) const: +n is a list quoted once, ''(...)")
	(cc-check "const" "(defq +a '(\q.md\q) b '(1 2)"
		"	+c ''(\q.md\q)" "	+d '(lambda))" "(defq +n '(1 2 3))"))
(assert-list-eq "style: an if of a progn with no else, an if of a not with an else and with none, a cond of one clause; and of an ifn and a condn, the other way about"
	'("(1) style: (if tst (progn ...)) with no else is a (when)"
		"(2) style: (if (not tst) form else ...) is an (ifn tst form else ...)" "(3) style: a (cond) of one clause"
		"(7) style: (if (not tst) form) with no else is a (unless tst form)"
		"(8) style: (ifn tst (progn ...)) with no else is a (unless)"
		"(9) style: (ifn (not tst) form else ...) is an (if tst form else ...)"
		"(10) style: a (condn) of one clause" "(12) style: (ifn (not tst) form) with no else is a (when tst form)")
	(cc-check "style" "(if a (progn b c))" "(if (not a) b c)" "(cond ((a) b))" "(if a (progn b) c)"
		"(cond ((a) b) (:t c))" "(cond)" "(if (not a) b)" "(ifn a (progn b c))" "(ifn (not a) b c)"
		"(condn ((a) b))" "(condn ((a) b) (:t c))" "(ifn (not a) b)" "(ifn a b c)"))
(assert-list-eq "style: an ifn with no else, which gives its test, only where what it gives is lost: of a body and not its last, of a while, a cond that is lost, an each's function; not given to a function, kept, or the last of a defun or of a when that is"
	'("(1)" "(2)" "(3)" "(4)" "(5)" "(6)")
	(map (# (first (split %0 " ")))
		(cc-check "style" "(defun f (a) (ifn a (progn b c)) a)" "(while a (ifn (not a) b))" "(when z (cond (a (ifn a (progn b c))) (b)))"
			"(each (lambda (a) (ifn a (progn b c))) s)" "(each (# (ifn (not %0) b)) s)" "(defun f (a) (if z (ifn a (progn b c)) a) a)"
			"(f (ifn a (progn b c)))" "(defq x (ifn a (progn b c)))" "(defun f (a) (ifn a (progn b c)))"
			"(defun f (a) (when z (ifn (not a) b)))" "(defun f (a) (cond (a (ifn a (progn b c))) (b)))"
			"(map (lambda (a) (ifn a (progn b c))) s)" "(while (ifn a (progn b c)) d)")))
(assert-list-eq "style: a when, or an if with no else, of an and and one form; not with two forms, nor an if with an else; a not of an or, an and, an eql, and an = of two; not an = of three, a nql, nor a not of two"
	'("(1) style: (when (and ...) form) is an (and ... form)"
		"(2) style: (if (and ...) form) is an (and ... form)" "(7) style: (not (or ...)) is a (nor ...)"
		"(8) style: (not (and ...)) is a (nand ...)" "(9) style: (not (eql ...)) is a (nql ...)"
		"(10) style: (not (= a b)) is a (/= a b)")
	(cc-check "style" "(when (and a b) c)" "(if (and a b) c)" "(when (and a b) c d)" "(if (and a b) c d)"
		"(when (or a b) c)" "(when a (and b c))" "(not (or a b))" "(not (and a b))" "(not (eql a b))"
		"(not (= a b))" "(not (= a b c))" "(nql a b)" "(not (eql a b) c)"))
(assert-list-eq "style: nempty? and empty? of what can be :nil; not of a filter, a get, a name; a lock whose key is a call, read as (key timeout); not a name, a key and timeout, a string's; a catch whose handler reads _, at its top and inside it; not one of %0, nor a _ of the form caught"
	'("(1) style: (nempty? (some ...)) of :nil is :t, :nil a string: ask the value itself"
		"(2) style: (empty? (load ...)) of :nil is :nil, :nil a string: ask the value itself"
		"(3) style: (nempty? (mail-read-timeout ...)) of :nil is :t, :nil a string: ask the value itself"
		"(7) style: (with-read-lock (second ...) body) reads the call as (key timeout): name the key first"
		"(8) style: (with-write-lock (cat ...) body) reads the call as (key timeout): name the key first"
		"(12) style: a (catch form handler)'s handler reads _: the error is %0, its text, and %1 to %7 its parts"
		"(13) style: a (catch form handler)'s handler reads _: the error is %0, its text, and %1 to %7 its parts")
	(cc-check "style" "(nempty? (some f s))" "(empty? (load p))" "(nempty? (mail-read-timeout m 1))"
		"(nempty? (filter f s))" "(nempty? (get :x m))" "(nempty? s)" "(with-read-lock (second args) (f))"
		"(with-write-lock (cat a b) (f))" "(with-read-lock (file 60000000) (f))"
		"(with-write-lock (\qle/m\q t) (f))" "(with-read-lock path (f))" "(catch (f) (print _))"
		"(catch (f) (progn (g (str _)) :t))" "(catch (f) (progn (print %0) :t))" "(catch (ui-title-bar _ x) :t)"))
(assert-list-eq "style: an elem-get of 0, 1, 2 and -2; not of 3, -1, a name, nor of three"
	'("(1) style: (elem-get s 0) is (first s)" "(2) style: (elem-get s 1) is (second s)"
		"(3) style: (elem-get s 2) is (third s)" "(4) style: (elem-get s -2) is (last s)")
	(cc-check "style" "(elem-get a 0)" "(elem-get a 1)" "(elem-get a 2)" "(elem-get a -2)"
		"(elem-get a 3)" "(elem-get a -1)" "(elem-get a i)" "(elem-get a 0 b)"))
(assert-list-eq "style: a lambda that gives a function of the system its args in order and no more, short and long, ! too; not one that gives another order, fewer, the same twice or more, nor of a macro"
	'("(1) style: (# (print %0)) is (const print), or print where it is a local"
		"(2) style: (# (list %0 %1)) is (const list), or list where it is a local"
		"(3) style: (# (!)) is (const !), or ! where it is a local"
		"(4) style: (lambda (x) (str x)) is (const str), or str where it is a local"
		"(5) style: (lambda (a b) (list a b)) is (const list), or list where it is a local")
	(cc-check "style" "(each (# (print %0)) l)" "(map (# (list %0 %1)) a b)" "(map! (# (!)) '() 0 3)"
		"(map (lambda (x) (str x)) l)" "(map (lambda (a b) (list a b)) a b)"
		"(map (lambda (a b) (list b a)) a b)" "(map (lambda (a &ignore) (str a)) a b)"
		"(map (lambda (x) (str x x)) l)" "(each (# (prin %0 \q \q)) l)" "(map (lambda (x) (inc x)) l)"))
(assert-list-eq "doc: a comment of another name, or of more or fewer things than it takes; a list or a choice is one thing, a rest may be named"
	'("(2) doc: says (h ...), this is (g ...)" "(5) doc: (k) is said to take 1, it takes 2" "(8) doc: (m) is said to take 3, it takes 2")
	(cc-check "doc" "(defun g (a b &optional c)" "	; (h a b [c]) -> x" "	1)" "(defun k (a b)" "	; (k a) -> x" "	1)"
		"(defun m (a b)" "	; (m a b c) -> x" "	1)" "(defun n (a &rest b)" "	; (n a b c) -> x" "	1)"
		"(defun o (a)" "	; (o (x y) | z) -> x" "	1)" "(defmacro p (a &optional b)" "	; (p a [b]) -> x" "	1)"))
(assert-list-eq "enum: a field named size"
	'("(2) enum: a field named size is the (enums)'s own count of its fields")
	(cc-check "enum" "(enums +x 0" "	(enum a size b))" "(enums +y 0 (enum a sizes b))"))
(assert-list-eq "capture: a function given to another of the file that uses a name the other has as a parameter, called or not; not one of its own, nor one the other has not; and a name the other makes with a (defq) of its own; not one made in a function inside it"
	'("(5) capture: visit in the function given to (walk) is a name of (walk), it is that one it has"
		"(9) capture: name in the function given to (walk) is a name of (walk), it is that one it has"
		"(15) capture: said in the function given to (runner) is a name of (runner), it is that one it has")
	(cc-check "capture" "(defun walk (name visit) (visit name))" "(defun fold (name step)"
		"	(walk name (lambda (x) (step x))))" "(defun fold2 (name visit)" "	(walk name (lambda (x) (visit x))))"
		"(defun fold3 (thing step)" "	(walk thing (lambda (name) (defq visit 1) (list name visit step))))"
		"(defun fold4 (thing)" "	(walk thing (# (cat %0 name))))" "(defun fold5 (thing)"
		"	(walk thing (lambda (x) (list x))))" "(defun runner (name say)"
		"	(defq said (list)) (each (lambda (x) (defq inner 1) x) said) (say 1))" "(defun user1 ()"
		"	(runner 1 (lambda (line) (push said line))))" "(defun user2 ()"
		"	(runner 1 (lambda (line) (list inner line))))"))
(assert-list-eq "held: a stdio made and not kept in a name"
	'("(1) held: a (create-stdio) that is not kept in a name is let go of at once, (defq stdio (create-stdio))"
		"(4) held: a (create-stdio) that is not kept in a name is let go of at once, (defq stdio (create-stdio))")
	(cc-check "held" "(when (create-stdio) (print 1))" "(when (defq stdio (create-stdio)) (print 1))"
		"(when (and (defq stdio (create-stdio)) (defq args 1)) 1)" "(if (and x (create-stdio)) 1)"))
(assert-list-eq "cut: a (str ) cut to a number written there; not to a length worked out, nor from other than 0"
	'("(1) cut: a (str ) cut to 200 is an error if it is shorter, (min 200 (length s))")
	(cc-check "cut" "(prin (slice (str _) 0 200))" "(slice (defq t (str _)) 0 (min 200 (length t)))"
		"(slice (str x) 2 5)" "(slice s 0 8)"))
(assert-list-eq "width: (char) of a width written there of more than 8, or 0; not one of 1 to 8, nor a name"
	'("(1) width: (char x 32) makes no more than 8 bytes, of 1 to 8" "(2) width: (char x 0) makes no more than 8 bytes, of 1 to 8")
	(cc-check "width" "(defq z (char 0 32) a (char 0 8))" "(char 1 0)" "(char 0 +long_size)" "(char c)"))
(assert-list-eq "made: a + name given a list made as it runs; not a quoted one, nor a number, nor a name of *stars*"
	'("(1) made: +scenes is a list made by (map), put in as a form where it is used, make it a *name*")
	(cc-check "made" "(defq +scenes (map (const first) (scene-list)) +size 4)" "(defq +ok ''(1 2) *scenes* (map f l) +quoted (list quote l) +name (cat a b))"))
(assert-list-eq "inner: (const f) of a function made inside another; not of one at the top"
	'("(3) inner: pass is made inside a function, it is not there as the file is read, (const) has nothing to take")
	(cc-check "inner" "(defun outer ()" "	(defun pass (x) x)" "	(each (const pass) l))" "(defun top (x) x)" "(each (const top) l)"))
(assert-list-eq "eqlist: eql or nql of a quoted list with a str or a list in it; not one of numbers or symbols, an empty one, nor a symbol"
	'("(1) eqlist: (eql) of a quoted list with a str or a list in it, those are never the same objects as another's, compare (str ) of each"
		"(2) eqlist: (nql) of a quoted list with a str or a list in it, those are never the same objects as another's, compare (str ) of each")
	(cc-check "eqlist" "(eql got '(({monday} 2)))" "(nql got '({a}))" "(eql got '(2 0))" "(eql got '(a :b))" "(eql got '())" "(eql got 'a)"))
(assert-list-eq "index: (elem-get x (!)) in an iterator's function; not of one it makes, nor one whose length it looks at, nor (inc (!)), and of a nested one its own; a quoted table written with its '"
	'("(1) index: (elem-get bs (!)) in the function of (each), give bs to it beside the others, (each (lambda (... e) ...) ... bs)"
		"(5) index: (elem-get bs (!)) in the function of (each), give bs to it beside the others, (each (lambda (... e) ...) ... bs)"
		"(6) index: (elem-get '(:d7 :d8) (!)) in the function of (each), give '(:d7 :d8) to it beside the others, (each (lambda (... e) ...) ... '(:d7 :d8))")
	(cc-check "index" "(each (lambda (a) (print (elem-get bs (!)))) as)" "(each (lambda (a) (defq ev (g a)) (elem-get ev (!))) as)"
		"(each (# (and (< (!) (length bs)) (elem-get bs (!)))) as)" "(map (# (+ %0 (elem-get bs (inc (!))))) as)"
		"(each (# (each (# (elem-get bs (!))) cs)) as)" "(each (lambda ((a b)) (defq to (elem-get '(:d7 :d8) (!))) (list a b to)) as)"))
(assert-list-eq "collect: (defq out (list)) then an (each) to (push out x); not to a list with things in it, nor a push of two"
	'("(3) collect: (defq out (list)) then (each) to (push out x), it is (defq out (map ... as))")
	(cc-check "collect" "(defun f (as)" "	(defq out (list))" "	(each (# (push out (g %0))) as)" "	(defq todo (list 1))"
		"	(each (# (push todo %0)) as)" "	(defq o2 (list))" "	(each (# (push o2 %0 %0)) as))"))
;a .vp file of its own, the names of the others' (defq)s are what it is checked against
(defq cc_vp "tests/scratch/tmp_check_test.vp" cc_said (list))
(save (cat "(defq +ae_ctr 0 +cc_own 8)" cc_lf) cc_vp)
(pipe-run (cat "check -c vpname " cc_vp) (# (push cc_said %0)))
(pii-remove cc_vp)
(assert-list-eq "vpname: a + name of a .vp file's (defq) another .vp file's (defq) gives too; not one of its own alone"
	'("(1) vpname: +ae_ctr is given by a (defq) in lib/crypto/lisp.vp as well: read by the one assembler task the second is of the first's value, give it a prefix of this file's own")
	(map (# (slice %0 (inc (length cc_vp)) -1)) (filter (const nempty?) (split (join cc_said "") cc_lf))))
;a .shader file, of a language of its own: with every check asked for only
;its numbers and its brackets are looked at, nothing that is of Lisp
(defq cc_shader "tests/scratch/tmp_check_test.shader" cc_said (list))
(save (cat "(max p 0.0000001)" cc_lf "(vec3 -0.57735 0.5 1.25000)" cc_lf "(* dx {0.00000000000000000001})" cc_lf
	"(if a b (progn (n2d 0.0001)))" cc_lf) cc_shader)
(pipe-run (cat "check " cc_shader) (# (push cc_said %0)))
(pii-remove cc_shader)
(assert-list-eq "places: a shader's number of more than 4 places; not one of 4, a 0 on its end, a str, nor what is of Lisp"
	'("(1) places: 0.0000001 has more than 4 places, a shader's number is rounded to 4, write it as a str"
		"(2) places: -0.57735 has more than 4 places, a shader's number is rounded to 4, write it as a str")
	(map (# (slice %0 (inc (length cc_shader)) -1)) (filter (const nempty?) (split (join cc_said "") cc_lf))))
(assert-list-eq "places: not asked of Lisp, where a number of more places is a fixed"
	'() (cc-check "places" "(n2d 0.57735)"))
(save (cat "(cond ((< kind 1.5) a) ((and (> kind 1.5) (< kind 2.5)) b))" cc_lf "(if (> other 3.5) a)" cc_lf
	"(if (< (:x p) 1.5) a (if (< (:x p) 2.5) b))" cc_lf "(if (> k 0.5) (< k 1.5))" cc_lf) cc_shader)
(setq cc_said (list))
(pipe-run (cat "check -c halves " cc_shader) (# (push cc_said %0)))
(pii-remove cc_shader)
(assert-list-eq "halves: a shader's name held against two halves is a kind by its number; not one half, a part of a vector, nor 0.5 and one more"
	'("(1) halves: kind and 1.5" "(1) halves: kind and 1.5" "(1) halves: kind and 2.5")
	(sort (map (# (first (split (slice %0 (inc (length cc_shader)) -1) ","))) (filter (const nempty?) (split (join cc_said "") cc_lf)))))
(save (cat "(stream-seek s 0 0)" cc_lf "(stream-seek s 0 +from_end)" cc_lf "(stream-seek s 0 whence)" cc_lf
	"(file-stream file 1)" cc_lf "(file-stream file)" cc_lf "(host-new? 6)" cc_lf "(host-new? 1000)" cc_lf "(bits? way +open_down)" cc_lf "(bits? way 2)" cc_lf) cc_file)
(setq cc_said (list))
(pipe-run (cat "check -c coded " cc_file) (# (push cc_said %0)))
(pii-remove cc_file)
(assert-list-eq "coded: a number where a call takes a code that has a name; not its name, nor a var"
	'("(1) coded: 0 given to (stream-seek) is one of +from" "(4) coded: 1 given to (file-stream) is one of +file_open"
		"(6) coded: 6 given to (host-new?) is one of +host_can" "(9) coded: 2 given to (bits?) is one of a (bits)")
	(map (# (slice %0 (inc (length cc_file)) -1)) (filter (const nempty?) (split (join cc_said "") cc_lf))))
(save (cat "(scatter (Fmap) (code {a}) one (code {b}) two (code {a}) three)" cc_lf "(scatter (Fmap) +a +b +b +a)" cc_lf) cc_file)
(setq cc_said (list))
(pipe-run (cat "check -c twice " cc_file) (# (push cc_said %0)))
(pii-remove cc_file)
(assert-list-eq "twice: a key a map is made with two times; not a value that is a key"
	'("(1) twice: code {a} is a key of this map already, only the last is had by it")
	(map (# (slice %0 (inc (length cc_file)) -1)) (filter (const nempty?) (split (join cc_said "") cc_lf))))
(assert-list-eq "time: whole seconds as microseconds, where a time is given or held against the time now, and a bare 1000000 of a sum; not of what may be no time, a part of a second, nor one written so"
	'("(1) time: 5000000 is (* 5 +second), of root.inc" "(2) time: 1000000 is +second, of root.inc"
		"(3) time: 30000000 is (* 30 +second), of root.inc" "(4) time: 2000000 is (* 2 +second), of root.inc"
		"(5) time: 1000000 is +second, of root.inc")
	(cc-check "time" "(task-sleep 5000000)" "(mail-read-timeout m 1000000)" "(while (< (- (pii-time) t0) 30000000) (task-sleep 1500000))"
		"(defq until (+ (pii-time) 2000000))" "(/ (- now t0) 1000000)" "(defq ids 1000000 far (+ n 1000000) k (* n 2000000))"
		"(task-sleep (* 5 +second))" "(task-sleep 0)"))
(assert-list-eq "fields: two or more of the one record side by side, each to its field's name; not one, of two records or two sets, by another name, apart, nor in a (setq)"
	'("(1) fields: fields of the one record: (enum-bind +car car s v)"
		"(2) fields: fields of the one record: (enum-bind +nn_layer l bias size at)")
	(cc-check "fields" "(defq i 0 s (elem-get car +car_s) v (elem-get car +car_v) j 1)"
		"(defq bias (elem-get l +nn_layer_bias) size (elem-get l +nn_layer_size) at (elem-get l +nn_layer_at))"
		"(defq s (elem-get car +car_s) speed (elem-get car +car_v))" "(defq s (elem-get a +car_s) v (elem-get b +car_v))"
		"(defq s (elem-get a +car_s) v (elem-get a +bus_v))" "(defq s (elem-get a +car_s) i 0 v (elem-get a +car_v))"
		"(setq s (elem-get a +car_s) v (elem-get a +car_v))"))
(assert-list-eq "early:a + constant that is a quoted list used in the (defq) that makes it, in a function there too; not in a later (defq), nor a number"
	'("(1) early: +tt is used in the (defq) that makes it, where it is not yet a constant, use it in a later (defq)"
		"(2) early: +tt is used in the (defq) that makes it, where it is not yet a constant, use it in a later (defq)")
	(cc-check "early" "(defq +tt ''((1) (2) (3)) m (map (lambda (x) :nil) +tt)" "	f (lambda () (length +tt)))"
		"(defq +ok ''((1) (2)) n 5)" "(defq m2 (length +ok) +num 5 k (* +num 2))"))
(assert-list-eq "args: a (# ) with a %n missing, whatever it is given to, and not one with them all or none; a (# ) with no %0 given to what calls it with something, an inner (# )'s %0 not its; not one with a %0, nor a lambda, nor one with a part put in, nor (each!) of no sequences; the :each of a map too"
	'(
		"(1) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)"
		"(2) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)"
		"(5) args: a (# ) with no %0 in it takes nothing, and (map) calls it with something, (lambda (x) ...)"
		"(6) args: a (# ) with no %0 in it takes nothing, and (. :each) calls it with something, (lambda (x) ...)"
		"(7) args: a (# ) with no %0 in it takes nothing, and (each!) calls it with something, (lambda (x) ...)"
		"(8) args: a (# ) with no %0 in it takes nothing, and (sort) calls it with something, (lambda (x) ...)"
		"(13) args: a (# ) with no %0 in it takes nothing, and (filter) calls it with something, (lambda (x) ...)")
	(cc-check "args" "(f (# (g %1)))" "(f (# (g %0 %2)))" "(f (# (g %0 %1)))" "(f (# (g)))"
		"(map (# (<< 1 (!))) slots)" "(. m :each (# (print 1)))" "(each! (# (f)) (list a b))" "(sort l (# 0))"
		"(map (# (inc %0)) slots)" "(map (lambda (x) 1) slots)" "(defmacro m (p) `(each (# (f ,p)) s))"
		"(each! (# (f)) '() 0 9)" "(filter (# (g (# %0))) l)" "(f (# (g)))"))
(assert-list-eq "args: a (# ) of so many %n given to what calls it with another number: (reduce) two, (map) one a sequence, (each!) one a sequence of its list, %1 alone one; not when it matches, nor an inner (# )'s %n, nor an :each, a map's two and a set's one, nor (filter!)"
	'("(1) args: a (# ) of 1 %n takes 1, and (reduce) calls it with 2, (lambda (x y) ...)"
		"(2) args: a (# ) of 2 %n takes 2, and (map) calls it with 1, (lambda (x) ...)"
		"(3) args: a (# ) of 1 %n takes 1, and (each!) calls it with 2, (lambda (x y) ...)"
		"(10) args: a (# ) of 1 %n takes 1, and (reduce) calls it with 2, (lambda (x y) ...)"
		"(10) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)"
		"(11) args: a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)")
	(cc-check "args" "(reduce (# (push %0 1)) l (list))" "(map (# (+ %0 %1)) a)" "(each! (# (g %0)) (list a b) 0 3)"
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
	(cc-check "ignore,param,empty" "(each (lambda (k (a &ignore b)) b) x)" "(defun f (bits) bits)" "(list () x)"
		"(lambda (x (y z when)) z)" "(ui-window w ())" "(lambda () 1)" "(list (list) '())"))
;a call of what nothing names: not of a function of the file, made later
;in it, nor a parameter that is a function, nor a name a macro makes, nor
;a clause of a cond or a binding of a let, which are no calls
(assert-list-eq "unbound: a call of nothing, in a cond and a let too; not what the file, a parameter or a macro names; what a raise names, a field and a pair, called in a method; not a call of nothing beside it"
	'(
		"(1) unbound: no-such is called, and is no function or macro of the system, of this file, or of what it imports"
		"(3) unbound: nor-this is called, and is no function or macro of the system, of this file, or of what it imports"
		"(4) unbound: nor-that is called, and is no function or macro of the system, of this file, or of what it imports"
		"(9) unbound: nor-this is called, and is no function or macro of the system, of this file, or of what it imports")
	(cc-check "unbound" "(defun f (x fn) (no-such x) (later x) (fn x))" "(defun later (x) x)"
		"(defun g (x) (cond (x (nor-this x)) ((> x 1) 2)))" "(defun h (x) (let ((a 1)) (nor-that a)))"
		"(defmacro gen (n) `(defun ,(sym (cat \qmade-\q n)) () 1))" "(defun k () (made-one))" "(defun f (this)"
		"	(raise :noise (fold (get :f this)))" "	(noise (fold (nor-this 1))))"))
(assert-list-eq "past: an inc of an rfind, as it is and in an ifn; not an inc of a find"
	'("(1) past: (inc) of an (rfind), which gives the place after what it found already"
		"(2) past: (inc) of an (rfind), which gives the place after what it found already")
	(cc-check "past" "(slice p 0 (inc (rfind \q/\q p)))" "(slice p 0 (inc (ifn (rfind \q/\q p) -1)))" "(inc (find x s))"))
(assert-list-eq "shift: a logical shift of a difference; not a signed one, nor of a sum"
	'("(1) shift: (>>) of a difference, a logical shift: one less than 0 is made large, (>>>) shifts it signed")
	(cc-check "shift" "(>> (- psd m) 5)" "(>>> (- psd m) 5)" "(>> (+ a b) 1)"))
(assert-list-eq "def: a method of what def or set gives; not a def of what a method gives"
	'("(1) def: a method of what (def) gives, the last value it set, not the env: (def (. env :method) ...)"
		"(2) def: a method of what (set) gives, the last value it set, not the env: (def (. env :method) ...)")
	(cc-check "def" "(. (def v :paper 1) :dirty)" "(. (set v :value 2) :dirty)" "(def (. v :dirty) :paper 1)"))
(assert-list-eq "char: of a code, of a +char_ name and of one with no escape, each the char it is; not of a variable"
	'("(1) char: (ascii-char 10) is a char, write it \q\\n\q"
		"(2) char: (ascii-char +char_tab) is a char, write it \q\\t\q"
		"(3) char: (ascii-char 4) is a char, write it \q\\x04\q"
		"(4) char: (ascii-char 65) is a char, write it \qA\q")
	(cc-check "char" "(ascii-char 10)" "(ascii-char +char_tab)" "(ascii-char 4)" "(ascii-char 65)" "(ascii-char x)"))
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
	(cc-check "kind" "(fixeds 1 2.0)" "(nums 1.5 -2 x)" "(ints (n2q x))" "(doubles +float_1 +double_1 (const (n2d 3)))"
		"(defun f (x) (defq out (doubles)) (push out 1.0 x (n2d x)))" "(defun g () (defq o (cap 4 (path))) (elem-set o 0 5))"
		"(fill (nums) 3 0.0)" "(defq a (fixeds) b (fixeds))" "(defun h () (push a 7))"
		"(doubles 0.0)" "(doubles +double_0 -4607182418800017408)"))
(assert-list-eq "kind: not of a name that may be another thing, of what is not seen, nor of what is quoted" '()
	(cc-check "kind" "(defq a (fixeds) b (fixeds))" "(defun f (a) (push a 7))" "(defun g () (setq b x) (push b 7))"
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
	(cc-check "conv" "(defq a (n2d 60))" "(defun f (x) (+ x (n2d 60) (const (n2d 3)) (const (/ (n2d 1) (n2d 3))) (n2d x)))"
		"(each (lambda (v) (* v (n2f -0.5))) l)" "(map (# (* %0 (n2q 2))) l)"
		"(defun h (x) (* x (const (n2d 0.25)) (n2i 7)))" "(defun g () '((n2d 5)))"
		"(defq +b (n2d 60) +c (list (n2d 61)) c (n2d 2))" "(defun k () (* (const (n2d 34)) (const (n2d 33))))"
		"(defun m () (+ (const (n2d 33)) (const (n2d 33))))"))
(assert-list-eq "bracket: more opened than closed, and more closed than opened; not one in a str or a comment"
	'("(1) bracket: 1 not closed by the end of the file")
	(cc-check "bracket" "(defq a (list 1 2)" "{a ) str} ;a ) comment"))
(assert-list-eq "bracket: one that closes nothing"
	'("(1) bracket: 2 that close nothing")
	(cc-check "bracket" "(defq a 1))" "(defq b 2))"))
(assert-list-eq "stray: a name at the top of a file that is in no form; not a quoted one, nor a form, a number or a str"
	'("(2) stray: a name by itself at the top of the file, from, was a form closed before its end ?"
		"(3) stray: a name by itself at the top of the file, to, was a form closed before its end ?")
	(cc-check "stray" "(defq has (map f has))" "	from (max 0 a)" "	to (min b c))" "(defq x 1)" "'quoted" "42" "{a str}"))
(assert-list-eq "nothing is said of a line with a comment that begins ;check off, nor of the line after one"
	'("(3) style: a (cond) of one clause")
	(cc-check "style" "(cond ((a) b)) ;check off, tried on purpose" "(cond ((a) b))" "(cond ((a) b))"))
(assert-list-eq "all the checks are run when none are named"
	'("(1) progn: a (progn) round the else of an (if)" "(2) zero: 0.000001 is too small for a fixed, it is 0"
		"(2) conv: (n2d 0.000001) is made each time it runs: (const (n2d 0.000001)) where it is used once, a +name where it is used often")
	(progn (save (cat "(if a b (progn c))" cc_lf "(n2d 0.000001)" cc_lf) cc_file)
		(defq cc_said (list))
		(pipe-run (cat "check " cc_file) (# (push cc_said %0)))
		(map (# (slice %0 (inc (length cc_file)) -1)) (filter (const nempty?) (split (join cc_said "") cc_lf)))))
(pipe-run (cat "rm " cc_file) (lambda (&ignore) :nil))
