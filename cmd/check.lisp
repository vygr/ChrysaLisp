(import "lib/task/options.inc")
(import "lib/task/cmd.inc")
(import "lib/text/tree.inc")
(import "lib/files/files.inc")
(import "service/lock/app.inc")
(import "service/gui/shared.inc")

(defq usage `(
(("-h" "--help")
"Usage: check [options] [path] ...

    options:
        -h --help: this help info.
        -j --jobs num: max files per batch, default 0, as suits.
        -c --checks names: only these checks, a , between
            them, default all of them.

    Scan source files for what can be seen to be wrong,
    or better said another way, from the source alone.
    Each file is read as a tree, lib/text/tree.inc, so
    what is in a comment or a string is not looked at.
    Each thing found is a line: the file, the line, the
    check and what it found. Nothing is said of the line
    of a comment that begins ;check off, nor of the line
    after it.

    progn   a (progn) where there is one already, round
            the else forms of an (if) or an (ifn), or as
            the whole body of a (when), (unless), (while),
            (until), (defun), (defmacro) or (lambda).
    class   a class of characters, written as a string,
            that is not in order: (bskip), (bfind), (trim)
            and (split) look one up by halves, and find
            only some of it. (char-class) puts it in order.
    zero    a number written with a point that is too
            small for a fixed to hold, and so is 0.
    number  a number written with what is not a digit of
            its base, 12ab: the reader takes every letter and
            digit after a first one, its base by the second,
            x o or b, and makes the number of those up to
            the first that is not a digit of it, so 12ab is 12.
            1e9 1.5d 1.5f 1.5q 1e-3f and 0nan are numbers.
    places  in a .shader, a number written with more than 4
            places after its point. A shader's number is
            read as a fixed and rounded to 4 places,
            lib/gpu/shader.inc, so 0.00001 is 0: one that
            needs more is written as a str. It, halves,
            bracket and layout are all that is asked of a
            .shader, which is of a language of its own.
    coded   a number where a call takes a code that has a
            name: (stream-seek s 0 0) is +from_start,
            (host-new? 6) is +host_can_post, (bits? way 2)
            is one of a (bits), and (odd? n) asks of a 1.
    twice   a key that a (scatter (Fmap) key val ...) is given
            two times: only the last is had by it.
    halves  in a .shader, one name held against two halves or
            more, (< kind 1.5) and (< kind 2.5): a kind by its
            number. Name the kinds in an (enums), in a file the
            Lisp that gives them imports too, and ask by
            lib/gpu/shaders/kind.shader, (kind-to kind +x_y).
    shadow  a variable with the name of a function or a
            macro of the system, as a test of an (and), an
            (or) or a clause of a (cond) or a (condn): there it is taken
            as the function, and is always true.
    const   a + constant given a list of strings or numbers
            quoted once: it is run as a form where the
            constant is used, and is no form.
    made    a + constant given a list made as it runs, by
            (map), (filter), (list) or the like: a + name
            is put in where it is used, as the file is read,
            and a list put in is run as a form there. Make
            it a name of *stars*.
    inner   (const f) of a function made inside another: it
            is not there yet as the file is read, and the
            (const) has nothing to take.
    eqlist  (eql x '(...)) of a quoted list with a str or a
            list in it: two lists
            are eql if their elements are the same objects in
            the same order. A number or a symbol is, a str or
            a list in a quoted list is its own and is never the
            same object as one made elsewhere. Compare what
            they print as.
    again   a (defun) inside another, that uses a name the
            other made with a (defq) before it, and a (defq)
            of that name again after it, in the other: the
            (defq) is to the one name, in the other's
            environment, and what the inner function had by
            it is gone, from then on.
    unquote ,f, ,(const f), ,(f ...) or ~(f ...) in a
            backquote in a module,
            f a function of the module not exported: it is
            looked for as the form is made, when the
            function runs, and the module's names are gone.
    ignore  a name after &ignore in a (bind) list or a list
            of parameters, or a list in one: &ignore ends
            the list, and the name is never bound. & is the
            place that takes a thing and binds nothing. And a
            (bind) list that ends in &, (bind '(a b & &) x):
            what is not wanted to the end is &ignore. & at the
            end says there are no more, an error if there are;
            where that is meant, ;check off on the line.
    param   a list of parameters, or a list in one, whose
            first name is a macro of the system, (defun f
            (bits) ...): it is expanded as a call of it.
    names   a _ in the name a (defun) or (defmacro) makes,
            a - in a parameter of one or of a (lambda), or
            in a name a (defq) or (setq) makes, unless it
            is given a (lambda), a (#), a (const) or a
            symbol, a callable given a name, and camelCase
            of any of them, a lowercase letter straight
            before a capital. Callable code is kebab-case,
            a variable, a + constant or a *global* too,
            snake_case. The capitals of a class, an
            acronym or a flag, Tween, PNG-load, opt_C, are
            none of them faults. Nor a VP function's name,
            a path, which is never looked at.
    called  a parameter with the name of a function of the
            system, called as a function in the body, (defun
            f (get) (get x)): a call is bound to the system's
            function as the code is read, the one given is
            never called.
    empty   () given to a call, (list () x): it is run as
            a form, and calls nothing. (list) or '().
    past    (inc) of an (rfind), which gives the place after
            what it found already: one more is past it.
    shift   (>> (- a b) n), a logical shift of a difference:
            one less than 0 is made a large number, the place
            in a table of an AC-3 decoder 15 bits not 0.
            (>>>) shifts it as a signed number.
    def     (. (def env k v) :method): (def) and (set) give
            the last value they set, not the env, so the method
            goes to that. (def (. env :method) k v) instead.
    char    (ascii-char 10) of a code, or of a +char_ name:
            it is a char known as the file is read, and is
            written as one, \q\\n\q, with the escape the reader
            has for it, \\r \\f \\v \\n \\t \\q \\b \\\\, the
            char itself, or \\x and its code.
    conv    (n2d 60), (n2f) the same, of a number written
            there, anywhere, in a function or at the top: made
            each time it runs. (const (n2d 60)) where it is used
            once, made as the file is read; a +name in a defq
            where it is used often, of the file, the app or the
            library as far as it is used, the one instance,
            prebound where it is used, and says what it is; the
            same number in (const) 3 times in a file wants one;
            the library's, lib/consts/numbers.inc, where it has
            the number, +double_3, +double_1/4. (n2i 60) and
            (n2q 60) are 60 and 60.0, written so. A +name's own
            value in a defq is not looked into.
    kind    (fixeds 1 2), a number of another kind than the
            vector's: it is taken by its bits, as it is, so
            that is 0.00002 and not 1.0. Of (nums), (fixeds),
            (path), (doubles), (floats), (bytes), (shorts)
            and (ints), and of a (push), an (elem-set) or a
            (fill) to one made there, or to a name that is
            given nothing else in the function, or at the top.
            Of a number written there, a (n2d) or its like of
            one, or a +double_ or +float_ name. A 0 is one too.
            One no fixed can hold is (const (str-to-double
            \q1.0717967697244912\q)), never its bits as a number.
    glyph   a number of the symbol font's, 0xe000 to 0xf8ff,
            in the buttons of a (ui-title-bar) or (ui-buttons):
            it is drawn as nothing if the font has no such
            glyph, the +sym_ name of lib/consts/symbols.inc is
            the one that is there.
    unbound a call of what is no function or macro of the
            system, nor named by the file or anything it
            imports, at any depth: a program, or a module.
            What runs it may give it more, the tests their
            suite, the diagrams make's, the assembler the files
            it includes into the env it compiles in.
    early   a + constant that is a quoted list, used in the
            (defq) that makes it: there it is not yet a
            constant, and is the quote and the list, two things.
    copy    (each f (slice a s e) (slice b s e)) or the like,
            every sequence given to (each), (map), (some),
            (every), (notany), (notevery), (filter) or a
            (reduce) with its init, a (slice), a (rest) or a
            (most) of the same part: each is copied to be
            walked once. The ! form walks that part of the
            one it is given, (each! f (list a b) s e), and (!)
            in it is then the index in the whole. A (reverse)
            is the part from the end, -1 0, and (reach),
            (rmap), (rsome), (rreduce) and (rfilter) walk from
            the end. A (rest) or a
            (most) of an empty one is (), where the ! form
            from 1, or to -2, is an error: if it can be empty
            it is not the same.
    index   (elem-get x (!)) in the function given to an
            iterator, (each), (map), (reduce), (some) and the
            rest, and their ! forms, not in an iterator inside
            it: x is walked beside what it is given, (each
            (lambda (a b) ...) as x). Not of an x the function
            makes, nor one whose (length x) it looks at, which
            may be shorter: walked beside, the walk would end
            at its end.
    collect (defq out (list)) and then at once (each (# (push
            out x)) seq), or of a (lambda), its whole function
            one (push) of one thing to that name: it is (defq
            out (map (# x) seq)), which is quicker.
    reverse (reverse (slice x s e)), two copies, is (slice x e s),
            one. Of a (rest) or a (most), (slice x -1 1) or
            (slice x -2 0), which of an empty one is an error.
    width   (char x n) of a number n written there that is
            not 1 to 8: (char) makes no more than 8 bytes,
            (char 0 32) is 8 of them, not 32.
    cut     (slice (str x) 0 n), a string of something cut to
            a number written there: one that is shorter than
            that is an error, (min n (length s)).
    style   (if tst (progn ...)) with no else, a (when);
            (if (not tst) form else ...), an (ifn), and
            with no else an (unless); the same of an (ifn),
            the other way about, one with no else only where
            what it gives is not used, as it gives its test
            if that is so and an (unless) gives :nil; a (cond) or a (condn) of
            one clause; and (when (and ...) form), or an
            (if) of one with no else, the (and) with the
            form as the last of it; (not (or ...)), a (nor),
            (not (and ...)), a (nand), (not (eql a b)), a
            (nql a b), and (not (= a b)) of two, a (/= a b);
            (elem-get s 0), 1, 2 and -2, a (first s),
            (second s), (third s) and (last s); a
            (with-read-lock (f ...) body) or write lock of a
            call, read as (key timeout): name the key first;
            (nempty? (some ...)) or (empty? ...) of a some,
            find, rfind, load or mail-read-timeout, which can
            be :nil, a string: nempty? of it is :t; a
            (catch form handler) whose handler reads _, the
            error being %0, its text, and %1 to %7 its parts;
            a (# (f %0 ... %n)), (# (f)) or (lambda (a b)
            (f a b)) that gives a function of the system its
            args in order and no more, a (const f).
    doc     a ; (name args) -> result comment under a
            (defun) or (defmacro) that is of another name,
            or of more or fewer things than it takes.
    enum    a field of an (enums) named size: the name it
            makes is the one the (enums) makes for how many
            fields there are.
    bracket brackets that do not pair, more opened than
            closed or more closed than opened. The file does
            not load.
    stray   a name by itself at the top of a file, in no form.
            A bracket closed a form before its end, and the
            rest of it is run by itself.
    scan    a form at the top that does not begin its line,
            or a ( that begins a line inside a form. A line
            that begins with a ( is a form at the top, as the
            source is laid out, to (tree-read) of heads, and
            so to (files-scan), includes and make docs.
    layout  a line indented by spaces, or a space in its indent
            after its tabs, the tree indents with tabs; a space
            or a tab at the end of a line; a carriage return;
            a file that does not end with a line feed. A line
            begun or ended inside a string is the string's.
    bullets in a .md, an item of a list, *, - or a number
            and a point, a sub-item's too, with a line of
            text straight above it: the tree's docs have a
            blank line before each, a heading excepted. It
            is all that is asked of a .md; a code block in
            it is let be.
    override a (defun) or a (defmacro) of a name that every
            task has from root.inc, or on a desktop from what
            its apps share, service/gui/shared.inc, in a file
            those do not import: the file is refused as it is
            read, Function override ! And a (defq) at the top
            of a +name of theirs, not_a_symbol there.
    args    a (# ...) given to (map), (each), (filter), (some),
            (reduce), (sort), (lines!) or the like, or the :each
            of a map or a set, that takes another number than
            it is called with: one a %n in it, none of no %n,
            and a %n in an inner (# ) its own; an iterator
            gives an element of each sequence, reduce and sort
            two; an :each, of a map two and a set one, only one
            of no %n.
    global  a *name* made at the top of a module, not
            exported, used in a function of it: it is looked
            for when the function runs, and is gone by then.
    self    in the method :m of a class, a (call :c :m '(:r0
            ...)) of the same method of this class or one
            above it, that is not static: a call goes by the
            vtable of the object, and of one of this class
            that is this method again, for ever. s-call for
            the one above, d-call for a class's own.
    held    a (create-stdio) that is not kept in a name, by a
            (defq). It is let go of as soon as it has been
            looked at, its streams say they are stopping, and
            what is written after may not be read.
    struct  in a module, a file with an (env-push), a field
            of a structure, in (getf), (setf) or (setf->),
            that no (structure), (enums) or (defq) gives, of
            this file, of what it imports, and of what those
            import, nor of what root.inc imports. A module that
            works only because what loaded it first had
            imported the structure fails on its own. And
            in any file, a (structure +x) where root.inc's
            imports have a +x already.
    vpname  a + name given by a (defq) in a .vp file that a
            (defq) of another .vp file gives as well. The
            assembler reads the files of its jobs into the one
            environment, and a + name is put in as it is read:
            where the two are read by the one task, the second
            file's (defq) of it is of the first's value, a number
            where a name is to be. A prefix of the file's own.
    capture a function written where it is given to another
            of this file, or of a file it imports, that uses
            a name the other has as a parameter, or makes
            with a (defq). A name is found where a function
            is called from, so it is the other's that is had.

    time    a whole number of seconds written as microseconds,
            5000000, where a time is given, or added to, taken
            from or held against (pii-time), or a bare 1000000
            in a (*) or a (/): (* 5 +second), of root.inc.
    fields  two or more fields of the one record, one after
            the other in a (defq), each to a var of the name of
            its field: (enum-bind +car car s v) in its place,
            lib/class/struct.inc, the least work of a read each.

    A path that is a folder is the source files in it,
    .vp, .inc, .lisp, .mtn and .shader, and the docs,
    .md, at any depth. If no
    paths given on command line then will test files
    from stdin. Of those, and of a folder given,
    the files of tests/scratch/ are left out: what is tried
    out there is not held to any of this; nor are those of
    deps/, other projects' sources and docs. A file given by
    its own path is looked at, wherever it is.")
(("-j" "--jobs") ,(opt-num 'opt_j))
(("-c" "--checks") ,(opt-str 'opt_c))
))

(defq +check_names ''("global" "progn" "class" "zero" "number" "shadow" "const" "style" "doc" "enum" "capture" "held" "stray" "bracket" "args" "early" "cut" "made" "inner" "eqlist" "again" "unquote" "ignore" "self" "copy" "index" "collect" "reverse" "width" "struct" "vpname" "param" "names" "called" "empty" "past" "shift" "def" "char" "conv" "kind" "glyph" "unbound" "scan" "override" "places" "layout" "bullets" "time" "fields" "halves" "coded" "twice")
	+char_class_quote (char-class "'`,~") +char_class_nonzero (char-class "123456789")
	+char_class_decimal (char-class "0123456789.")
	;the source files and the docs, what is asked of a shader, a language of
	;its own, and a doc is asked only of its bullets
	+check_exts ''(".vp" ".inc" ".lisp" ".mtn" ".shader" ".md") +check_shader ''("places" "bracket" "layout" "halves")
	;what is given a time, and what one is added to or held against by
	+time_heads ''("task-sleep" "mail-timeout" "mail-read-timeout" "mail-await" "child-loop" "job-child" "keeper-child" "job-timeout")
	+time_sums ''("+" "-" "<" "<=" ">" ">=" "min" "max")
	+char_class_opens (char-class "\q;{")
	;the heads (tree-read) is given, by (files-scan), includes and make docs
	+tree_heads (list quote (cat +scan_kinds '("defq" "defcvar" "defun" "defmacro" "enums" "bits"
				"def-class" "structure" "def-struct"))))

;where a class of characters is, of what a function is given, from 1
(defq *class_at* (scatter (Fmap 11) "bskip" 1 "bskipn" 1 "rbskip" 1 "rbskipn" 1
		"bfind" 2 "split" 2 "trim" 2 "trim-start" 2 "trim-end" 2))

;where the body of a form begins, of what is in it, its head 0
(defq *body_at* (scatter (Fmap 11) "top" 0 "clause" 1 "progn" 1 "#" 1 "each" 1 "each!" 1 "reach" 1
		"cond" 1 "condn" 1
		"when" 2 "unless" 2 "if" 2 "ifn" 2 "while" 2 "until" 2 "times" 2 "let" 2 "let*" 2 "lambda" 2
		"defun" 3 "defmacro" 3 "defmethod" 3))

(defun found (file node name &rest text)
	;kept till the file has been gone through, what is not to be said of
	;a line may be told after the thing on it is found
	(push *found* (list (elem-get node +tree_node_line) (cat file " (" (str (elem-get node +tree_node_line)) ") " name ": " (apply (const cat) text)))))

(defun forms-of (kids)
	; (forms-of kids) -> forms
	;what is in a form that is not a comment or an empty line. A quote
	;before a thing, ' ` , or ~, is a thing of its own in the tree: it is
	;left out, and the thing after it is (:quoted line node), not a form
	;that is run
	(defq forms (list) quoted :nil)
	(each (lambda (kid)
			(cond
				((find (elem-get kid +tree_node_kind) '(:comment :blank)))
				((and (eql (elem-get kid +tree_node_kind) :symbol) (= (bskip +char_class_quote (elem-get kid +tree_node_body) 0) (length (elem-get kid +tree_node_body))))
					(setq quoted :t))
				(quoted (push forms (list :quoted (elem-get kid +tree_node_line) kid)) (setq quoted :nil))
				((push forms kid))))
		kids)
	forms)

(defun node-text (node)
	; (node-text node) -> str
	;a node as it would be written on one line, as tree-text has it, and a
	;quoted one, (:quoted line node), check's own, which the tree does not
	;write, after its '. One that is not there, :nil, is ""
	(if (eql (first node) :quoted) (cat "'" (tree-text (elem-get node +tree_node_body))) (tree-text node)))

(defun check-progn (file forms head)
	(cond
		;(if tst form else ...), the first of the else forms
		((and (find head '("if" "ifn")) (> (length forms) 3)
				(defq at (some! (# (if (tree-form? %0 "progn") %0)) (list forms) :nil 3 -1)))
			(found file at "progn" "a (progn) round the else of an (" head ")"))
		;(when tst body ...), a body that is one (progn)
		((and (find head '("when" "unless" "while" "until")) (= (length forms) 3)
				(tree-form? (third forms) "progn"))
			(found file (third forms) "progn" "a (progn) is all the body of a (" head ")"))
		;a (defun) or (defmacro), the one form after the parameters, or a
		;(lambda), whose body is one (progn). Not a (# ): its body is one
		;form and may need a progn; a quoted one is no form, forms-of marks
		;it and tree-form? does not take it
		((and (find head '("defun" "defmacro" "lambda")) (= (length forms) (if (eql head "lambda") 3 4))
				(tree-form? (defq body (last forms)) "progn"))
			(found file body "progn" "a (progn) is all the body of a (" head ")"))))

(defun check-class (file forms head)
	(when (and (defq at (. *class_at* :find head)) (> (length forms) at)
			(eql (first (defq arg (elem-get forms at))) :string1))
		;the string as it is read, a \t in it a tab
		(defq cls (catch (first (read (string-stream (elem-get arg +tree_node_body)))) :t))
		(and (str? cls) (> (length cls) 1) (nql cls (char-class cls))
			(found file arg "class" (elem-get arg +tree_node_body) " given to (" head ") is not in order, (char-class " (elem-get arg +tree_node_body) ")"))))

(defun check-places (file node)
	;a shader's number is a fixed made a decimal of 4 places, (sh-decimal),
	;a 0 on its end is no place
	(and (find (elem-get node +tree_node_kind) '(:number :symbol)) (nempty? (defq text (elem-get node +tree_node_body)))
		(defq digits (if (find (first text) "+-") (rest text) text))
		(nempty? digits) (= (bskip +char_class_decimal digits 0) (length digits))
		(defq dot (find "." digits))
		(> (- (length (trim-end digits "0")) dot 1) 4)
		(found file node "places" text " has more than 4 places, a shader's number is rounded to 4, write it as a str")))

(defun number-kind? (digits)
	; (number-kind? str) -> :t | :nil
	;is it a number in decimal that says what kind it is, by an exponent, 1e9, a letter, 1.5d 1.5f 1.5q, or both
	(defq low (to-lower digits) n (length low) at (bskip "0123456789" low 0)
		whole (> at 0) at (if (eql (elem-get (cat low " ") at) ".") (bskip "0123456789" low (inc at)) at) said :nil)
	(when (and whole (eql (slice (cat low "  ") at (inc at)) "e"))
		(defq from (if (find (elem-get (cat low "  ") (inc at)) "+-") (+ at 2) (inc at)) to (bskip "0123456789" (cat low " ") from))
		(if (> to from) (setq said :t at to)))
	(and (not said) (found? (slice (cat low "   ") at (+ at 3)) "nan") (setq said :t at (+ at 3)))
	(and (< at n) (find (elem-get low at) "dfq") (setq said :t at (inc at)))
	(and whole said (= at n)))

(defun check-zero (file node)
	;a number with a sign before it is read as a symbol by the tree
	(and (find (elem-get node +tree_node_kind) '(:number :symbol)) (nempty? (defq text (elem-get node +tree_node_body)))
		(defq digits (if (find (first text) "+-") (rest text) text))
		(nempty? digits) (find (first digits) "0123456789.") (not (number-kind? digits))
		(find "." digits) (not (find "x" digits)) (not (find "e" digits))
		(/= (bskipn +char_class_nonzero digits 0) (length digits))
		(num? (defq val (catch (str-to-num digits) :t))) (= val 0)
		(found file node "zero" text " is too small for a fixed, it is 0")))

(defun check-number (file node)
	;a number written with what the reader leaves out: after its sign, a
	;first digit and all the letters, digits and points after it, its
	;base by the second, x o or b, else 10, and of those only up to the
	;first that is not a digit of its base, or a second point
	(and (find (elem-get node +tree_node_kind) '(:number :symbol)) (nempty? (defq text (elem-get node +tree_node_body)))
		(defq digits (if (eql (first text) "-") (rest text) text))
		(nempty? digits) (find (first digits) "0123456789") (not (number-kind? digits))
		(defq low (to-lower digits) at 0 points 0
			valid (case (if (> (length low) 1) (second low))
				("x" (setq at 2) "0123456789abcdef.")
				("o" (setq at 2) "01234567.")
				("b" (setq at 2) "01.")
				(:t "0123456789.")))
		(progn (while (and (< at (length low)) (find (elem-get low at) valid)
					(or (nql (elem-get low at) ".") (= (setq points (inc points)) 1)))
				(setq at (inc at)))
			(< at (length low)))
		(found file node "number" text " is read as " (slice text 0 (+ at (- (length text) (length digits))))
			", the reader leaves out all from the first that is not a digit of its base")))

(defun check-shadow (file forms head)
	;(and a b) is (condn (a) (b)), and a clause of a (cond) is a list
	;with its test first: a list whose first thing is the name of a
	;function is taken as a call of it, the name is bound to the function
	;as the code is read, and the variable is never looked at
	(each (lambda (node)
			(and (eql (elem-get node +tree_node_kind) :symbol) (. *root_names* :find (elem-get node +tree_node_body))
				(found file node "shadow" (elem-get node +tree_node_body) " as a test of (" head ") is taken as the function of the system, not the variable")))
		(cond
			((find head '("and" "or")) (rest forms))
			((find head '("cond" "condn"))
				(map (# (first (forms-of (elem-get %0 +tree_node_body)))) (filter! (# (and (eql (elem-get %0 +tree_node_kind) :form) (nempty? (forms-of (elem-get %0 +tree_node_body))))) forms 1 -1)))
			((list)))))

(defun check-const (file kids)
	;in a (defq), a + name, a ' and nothing but, and a list
	(defq kids (filter (# (not (find (elem-get %0 +tree_node_kind) '(:comment :blank)))) kids))
	(each (lambda (name quote lst)
			(and (eql (elem-get name +tree_node_kind) :symbol) (starts-with "+" (elem-get name +tree_node_body))
				(eql (elem-get quote +tree_node_kind) :symbol) (eql (elem-get quote +tree_node_body) "'") (eql (elem-get lst +tree_node_kind) :form)
				;one that begins with a string or a number is no form to run,
				;one that begins with a name may be meant as one
				(nempty? (defq in (forms-of (elem-get lst +tree_node_body))))
				(find (first (first in)) '(:string1 :string2 :number))
				(found file name "const" (elem-get name +tree_node_body) " is a list quoted once, ''(...)")))
		kids (rest kids) (rest (rest kids))))

(defun check-early (file kids)
	;in a (defq), a + name, a quote or two, and a list, then that name in
	;what is after it in the same (defq). The name is made a constant by
	;the (defq), so till that is done it is looked for as a variable is,
	;and what is found is (quote (...))
	(defq kids (filter (# (not (find (elem-get %0 +tree_node_kind) '(:comment :blank)))) kids))
	(each (lambda (name)
			(defq at (inc (!)))
			(when (and (eql (elem-get name +tree_node_kind) :symbol) (starts-with "+" (elem-get name +tree_node_body)) (< at (length kids))
					(eql (first (defq quote (elem-get kids at))) :symbol)
					(= (bskip +char_class_quote (elem-get quote +tree_node_body) 0) (length (elem-get quote +tree_node_body))))
				;past the quotes, to the list
				(while (and (< at (length kids)) (eql (first (defq lst (elem-get kids at))) :symbol)
						(= (bskip +char_class_quote (elem-get lst +tree_node_body) 0) (length (elem-get lst +tree_node_body))))
					(++ at))
				(when (and (< at (length kids)) (eql (first (elem-get kids at)) :form))
					(defq todo (list (slice kids (inc at) -1)))
					(while (defq nodes (pop todo))
						(each (lambda (node)
								(cond
									((eql (elem-get node +tree_node_kind) :form) (push todo (elem-get node +tree_node_body)))
									((and (eql (elem-get node +tree_node_kind) :symbol) (eql (elem-get node +tree_node_body) (elem-get name +tree_node_body)))
										(found file node "early" (elem-get name +tree_node_body) " is used in the (defq) that makes it, where it is not yet a constant, use it in a later (defq)"))))
							nodes)))))
		kids))

(defun check-eqlist (file forms head)
	;(eql x '(("a" 1))): the elements of lists are compared as objects, and
	;a str or a list in a quoted list is one of its own. Chris: "list
	;compares equal if all the members of the list are the same objects in
	;the same order", "That's because it just runs :array :eql !"
	(and (find head '("eql" "nql")) (= (length forms) 3)
		(some! (lambda (arg)
				(and (eql (elem-get arg +tree_node_kind) :quoted) (defq inner (tree-form? (elem-get arg +tree_node_body)))
					(some (# (find (first %0) '(:form :string1 :string2))) (forms-of inner)))) (list forms) :nil 1 -1)
		(found file (second forms) "eqlist" "(" head ") of a quoted list with a str or a list in it, those are never the same objects as another's, compare (str ) of each")))

(defun check-ignore (file forms head)
	;(bind '(a &ignore b) x), (lambda (a &ignore b)): &ignore ends the list,
	;b is never bound. & is the place that takes a thing and binds nothing
	(defq names (cond
			((and (eql head "bind") (> (length forms) 1) (eql (first (second forms)) :quoted))
				(tree-form? (third (second forms))))
			((and (find head '("defun" "defmacro")) (> (length forms) 2)) (tree-form? (third forms)))
			((and (eql head "lambda") (> (length forms) 1)) (tree-form? (second forms)))))
	;and each list in it, (lambda (k (a &ignore b)) ...)
	(defq todo (if names (list names) (list)))
	(while (defq names (pop todo))
		(setq names (forms-of names))
		(each (# (if (defq inner (tree-form? %0)) (push todo inner))) names)
		(and (defq at (some (# (and (eql (elem-get %0 +tree_node_kind) :symbol) (eql (elem-get %0 +tree_node_body) "&ignore") (!))) names))
			(< (inc at) (length names))
			(found file (elem-get names at) "ignore" "names after &ignore are never bound, it ends the list; & takes one thing and binds nothing"))
		;a bind of what is not wanted to the end of what it is given, its
		;last places &, is &ignore there. & there says there is no more, an
		;error if there is, which is seldom what is meant. Not with &most or
		;&rest, where the & after is a place of its own
		(and (eql head "bind") (nempty? names)
			(defq amp (# (and (eql (elem-get %0 +tree_node_kind) :symbol) (eql (elem-get %0 +tree_node_body) "&"))))
			(amp (last names))
			(notany (# (and (eql (elem-get %0 +tree_node_kind) :symbol) (find (elem-get %0 +tree_node_body) '("&most" "&rest")))) names)
			(defq at (length names))
			(progn (while (and (> at 0) (amp (elem-get names (dec at)))) (setq at (dec at))) :t)
			(found file (elem-get names at) "ignore" "a bind that ends in & is an error if given more, &ignore says the rest is not wanted; ;check off if more is an error"))))

(defun check-param (file forms head)
	;(defun f (bits) ...): a list of parameters is expanded as any list is,
	;and one whose first name is a macro of the system is a call of it
	(defq names (cond
			((and (find head '("defun" "defmacro")) (> (length forms) 2)) (third forms))
			((and (eql head "lambda") (> (length forms) 1)) (second forms))))
	(defq todo (if (and names (tree-form? names)) (list (tree-form? names)) (list)))
	(while (defq kids (pop todo))
		(defq inner (forms-of kids))
		(each (# (if (defq more (tree-form? %0)) (push todo more))) inner)
		(and (nempty? inner) (eql (first (first inner)) :symbol)
			(. *root_macros* :find (third (first inner)))
			(found file (first inner) "param" (third (first inner))
				" first in a list of parameters is the name of a macro of the system, the list is taken as a call of it"))))

(defun check-called (file forms head)
	;(defun f (get) (get x)): a call is bound to the function of the system
	;of its name as the code is read, so a function given as a parameter of
	;that name is never called, the system's is
	(defq at (cond
			((and (eql head "defun") (> (length forms) 3)) 2)
			((and (eql head "lambda") (> (length forms) 2)) 1))
		names (if (and at (defq params (tree-form? (elem-get forms at))))
			(filter (# (and (eql (elem-get %0 +tree_node_kind) :symbol) (. *root_names* :find (elem-get %0 +tree_node_body)))) (forms-of params))
			(list)))
	(when (nempty? names)
		(defq names (map (const third) names) todo (map (const tree-form?) (filter! (const tree-form?) forms (inc at) -1)))
		(while (defq kids (pop todo))
			(defq in (forms-of kids))
			(each (# (if (defq more (tree-form? %0)) (push todo more))) in)
			(and (nempty? in) (eql (first (first in)) :symbol) (find (third (first in)) names)
				(found file (first in) "called" (third (first in))
					" is a parameter called as a function, the call is of the function of the system of that name")))))

(defun check-past (file forms head)
	;(inc (rfind ...)): (rfind) gives the place after what it found, one
	;more is past it, (slice path 0 (inc (rfind "/" path))) cuts a letter
	;into the folder. And so (inc (ifn (rfind ...) n))
	(when (and (eql head "inc") (= (length forms) 2) (defq inner (tree-form? (second forms))))
		(defq in (forms-of inner))
		(and (nempty? in) (eql (first (first in)) :symbol)
			(or (eql (third (first in)) "rfind")
				(and (eql (third (first in)) "ifn") (> (length in) 1) (tree-form? (second in) "rfind")))
			(found file (second forms) "past" "(inc) of an (rfind), which gives the place after what it found already"))))

(defun check-shift (file forms head)
	;(>> (- a b) n): >> is a logical shift, a difference that is less than
	;0 is made a large number. >>> shifts it as a signed one. Not in a .vp,
	;where a shift is the VP's, of what it is, pointers apart
	(and (eql head ">>") (not (ends-with ".vp" file)) (> (length forms) 1) (defq inner (tree-form? (second forms)))
		(nempty? (defq in (forms-of inner))) (eql (first (first in)) :symbol) (eql (third (first in)) "-")
		(found file (second forms) "shift" "(>>) of a difference, a logical shift: one less than 0 is made large, (>>>) shifts it signed")))

(defun check-def (file forms head)
	;(. (def env ...) :method): (def) and (set) give the last value they
	;set, not the env, the method goes to that, a colour of a view say
	(and (eql head ".") (> (length forms) 1) (defq inner (tree-form? (second forms)))
		(nempty? (defq in (forms-of inner))) (eql (first (first in)) :symbol)
		(find (third (first in)) '("def" "set"))
		(found file (second forms) "def" "a method of what (" (third (first in))
			") gives, the last value it set, not the env: (def (. env :method) ...)")))

(defun char-literal (code)
	; (char-literal code) -> str
	;a char as the reader takes it in a string
	(cat "\q" (cond
			((defq at (find code '(13 12 11 10 9 34 8 92))) (cat "\\" (elem-get "rfvntqb\\" at)))
			((< 31 code 127) (char code))
			((cat "\\x" (slice (hex-encode (char code)) 0 2)))) "\q"))

(defun check-char (file forms head)
	;(ascii-char 10), (ascii-char +char_lf): a char known as the file is read,
	;written as one, "\n". Of a number, or a + name of the system's that is one
	(and (eql head "ascii-char") (= (length forms) 2) (find (first (second forms)) '(:number :symbol))
		(defq text (third (second forms)))
		(num? (defq code (cond
					((eql (first (second forms)) :number) (catch (str-to-num text) :nil))
					((starts-with "+char_" text) (. *char_codes* :find text)))))
		(found file (second forms) "char" "(ascii-char " text ") is a char, write it " (char-literal code))))

(defun conv-of (forms)
	; (conv-of forms) -> :nil | (head text)
	;(n2d 60) and its kind, (n2i) (n2q) (n2f), of a number written there
	(and (= (length forms) 2) (eql (first (first forms)) :symbol)
		(find (defq head (third (first forms))) '("n2d" "n2i" "n2q" "n2f"))
		(find (first (second forms)) '(:number :symbol))
		(nempty? (defq text (third (second forms))))
		(nempty? (defq digits (if (find (first text) "+-") (rest text) text)))
		(find (first digits) "0123456789")
		(= (bskip +char_class_decimal digits 0) (length digits))
		(list head text)))

(defun conv-lib (head text)
	; (conv-lib head text) -> :nil | str
	;the name lib/consts/numbers.inc has of the number (n2d text) or (n2f
	;text) makes, if it has one: a whole number -10 to 10, written so or
	;with only 0s after its point, or 1/N or -1/N written as its decimal
	(when (find head '("n2d" "n2f"))
		(defq kind (if (eql head "n2d") "+double_" "+float_")
			sign (if (eql (first text) "-") "-" "") digits (if (find (first text) "+-") (rest text) text)
			point (find "." digits) whole (if point (slice digits 0 point) digits)
			after (if point (slice digits (inc point) -1) ""))
		(if (eql whole "") (setq whole "0"))
		(cond
			((and (= (bskip "0" after 0) (length after)) (<= (str-to-num whole) 10))
				(cat kind (if (eql (str-to-num whole) 0) "" sign) (str (str-to-num whole))))
			((and (eql whole "0") (defq at (find after '("5" "25" "2" "125" "1" "0625" "05"))))
				(cat kind sign "1/" (elem-get '("2" "4" "5" "8" "10" "16" "20") at))))))

(defun each-form (top fnc)
	; (each-form top fnc)
	;each form of a file not quoted by a (\\') of its own, and the things in
	;it that are not a comment, given to a function
	(defq todo (list top))
	(while (defq nodes (pop todo))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(push todo kids)
					(fnc node (forms-of kids))))
			nodes)))

(defun seconds-of (node)
	; (seconds-of node) -> :nil | num
	;how many whole seconds a number written there is of, in microseconds
	(and (find (elem-get node +tree_node_kind) '(:number :symbol)) (nempty? (defq text (elem-get node +tree_node_body)))
		(= (bskip (const (char-class "0-9")) text 0) (length text))
		(> (defq num (str-to-num text)) 0) (= (% num +second) 0) (/ num +second)))

(defun now-of? (node)
	; (now-of? node) -> :nil | :t
	;is it the time now, (pii-time)
	(if (tree-form? node "pii-time") :t))

(defun time-of? (node)
	; (time-of? node) -> :nil | :t
	;is it the time now, or that less or more something
	(or (now-of? node) (and (or (tree-form? node "-") (tree-form? node "+"))
			(some (const now-of?) (forms-of (tree-form? node))))))

(defun check-halves (file top)
	;a kind comes to a pixel as a float and is told by a half either side
	;of it: one name held against two of them or more is of a set of kinds
	(defq seen (Fmap 11))
	(each-form top (lambda (node forms)
			(when (and (= (length forms) 3) (find (third (first forms)) '("<" ">")) (eql (first (second forms)) :symbol)
					(find (first (third forms)) '(:number :symbol)))
				(defq name (third (second forms)) half (third (third forms)))
				(when (and (ends-with ".5" half) (nql half "0.5"))
					(defq was (ifn (. seen :find name) (list)))
					(. seen :insert name (cat was (list (list half node))))))))
	(. seen :each (lambda (name tests)
			(if (some (# (nql (first %0) (first (first tests)))) tests)
				(each (lambda ((half node))
						(found file node "halves" name " and " half ", a kind by its number: name it in an (enums), ask by kind.shader"))
					tests)))))

;the calls that take a code, which of what they are given it is, and the
;set of its names
(defq +coded_calls (pmap
		"stream-seek" '(3 "+from") "file-stream" '(2 "+file_open") "pii-open" '(2 "+file_open")
		"host-new?" '(1 "+host_can") "task-priority" '(1 "+tk_priority") "gpu-notify" '(2 "+gpu_tell") "bits?" '(2 "a (bits)")))

(defun check-coded (file top)
	;a code written as its number, one digit or two, where a call takes it
	(each-form top (lambda (node forms)
			(when (and (> (length forms) 1) (eql (first (first forms)) :symbol)
					(defq name (third (first forms)) row (pfind +coded_calls name)))
				(bind '(at set) row)
				(when (> (length forms) at)
					(defq arg (elem-get forms at))
					(and (find (elem-get arg +tree_node_kind) '(:number :symbol)) (< (length (elem-get arg +tree_node_body)) 3)
						(= (bskip +char_class_decimal (elem-get arg +tree_node_body) 0) (length (elem-get arg +tree_node_body)))
						(found file arg "coded" (elem-get arg +tree_node_body) " given to (" name ") is one of " set)))))))

(defun check-twice (file top)
	;a key a map is made with two times, a key of an app's two actions say:
	;the first can not be had
	(each-form top (lambda (node forms)
			(when (and (> (length forms) 3) (eql (third (first forms)) "scatter") (defq kids (tree-form? (second forms)))
					(nempty? (defq map_forms (forms-of kids))) (find (third (first map_forms)) '("Fmap" "Lmap" "Xmap" "Emap")))
				(defq seen (Fmap 31))
				(each! (lambda (key)
						(when (even? (!))
							(defq text (if (defq parts (tree-form? key)) (join (map (# (str (third %0))) (forms-of parts)) " ")
								(third key)))
							(if (. seen :find text) (found file key "twice" text " is a key of this map already, only the last is had by it"))
							(. seen :insert text :t)))
					(list forms) 2)))))

(defun check-time (file top)
	;a second is +second, of class/lisp/root.inc, every sleep, wait and
	;timeout some of it: a whole number of them written as microseconds, of
	;what takes a time, added to, taken from or held against (pii-time), or
	;1000000 a thing is multiplied or divided by
	(each-form top (lambda (node forms)
			(when (and (> (length forms) 1) (eql (first (first forms)) :symbol))
				(defq head (third (first forms))
					all (or (find head +time_heads) (and (find head +time_sums) (some! (const time-of?) (list forms) :nil 1))))
				(if (or all (find head '("*" "/")))
					(each! (lambda (arg)
							(and (defq secs (seconds-of arg)) (or all (= secs 1))
								(found file arg "time" (elem-get arg +tree_node_body) " is " (if (= secs 1) "+second" (cat "(* " (str secs) " +second)"))
									", of root.inc")))
						(list forms) 1))))))

(defun field-of (name value)
	; (field-of name value) -> :nil | (set seq)
	;is a var bound to the field of its name of a record, at (elem-get car
	;+car_at): the name of the set, +car, and the record, car
	(and (eql (elem-get name +tree_node_kind) :symbol) (defq kids (tree-form? value "elem-get"))
		(= (length (defq forms (forms-of kids))) 3) (every (# (eql (elem-get %0 +tree_node_kind) :symbol)) forms)
		(starts-with "+" (defq field (third (third forms))))
		(ends-with (cat "_" (elem-get name +tree_node_body)) field)
		(list (slice field 0 (- -2 (length (elem-get name +tree_node_body)))) (third (second forms)))))

(defun check-fields (file top)
	;two fields or more of the one record, one after the other in a (defq),
	;each bound to a var of its own name, are an (enum-bind)
	(each-form top (lambda (node forms)
			(when (and (> (length forms) 4) (eql (third (first forms)) "defq"))
				(defq was :nil run (list) flush (lambda ()
						(if (> (length run) 1) (found file (first run) "fields" "fields of the one record: (enum-bind "
							(first was) " " (second was) " " (join (map (const third) run) " ") ")"))
						(clear run)))
				(each! (lambda (value)
						(when (= (logand (!) 1) 0)
							(defq name (elem-get forms (dec (!))) is (field-of name value))
							(unless (and is was (every (const eql) is was)) (flush))
							(setq was is)
							(if is (push run name))))
					(list forms) 2)
				(flush)))))

(defun check-conv (file top)
	;(n2d 60) or (n2f 60), of a number written there, is made each time it
	;runs, wherever it is, in a function or at the top: (const (n2d 60))
	;is made once as the file is read, for a number used once, and one
	;used often is a +name in a defq, of the file, the app or the library
	;as far as it is used, prebound into each place, the one instance;
	;lib/consts/numbers.inc has the common ones. (n2i 60) and (n2q 60)
	;are the numbers they are, written so. A +name's own value in a defq
	;is made once and is not gone into, nor what has a quote before it; a
	;number in (const) 3 times or more in a file wants a +name. No
	;function here calls itself
	(defq todo (list (list top :nil)) consts (Fmap 31))
	(while (defq item (pop todo))
		(bind '(nodes in_defq) item)
		(defq quoted :nil plus :nil)
		(each (lambda (node)
				(unless (find (elem-get node +tree_node_kind) '(:comment :blank))
					(defq was quoted after_plus plus)
					(setq quoted (and (eql (elem-get node +tree_node_kind) :symbol)
							(= (bskip +char_class_quote (elem-get node +tree_node_body) 0) (length (elem-get node +tree_node_body))))
						plus (and in_defq (eql (elem-get node +tree_node_kind) :symbol) (starts-with "+" (elem-get node +tree_node_body))))
					(when (and (not was) (not after_plus) (defq kids (tree-form? node)))
						(defq forms (forms-of kids)
							head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms)))
							conv (if (eql head "const")
								(and (= (length forms) 2) (defq inner (tree-form? (second forms))) (conv-of (forms-of inner)))
								(conv-of forms)))
						(cond
							(conv
								(bind '(kind text) conv)
								(defq said (if (eql head "const") (cat "(const (" kind " " text "))") (cat "(" kind " " text ")")))
								(cond
									((eql kind "n2i")
										(found file node "conv" said " is " (str (n2i (str-to-num text))) ", write it so"))
									((eql kind "n2q")
										(found file node "conv" said " is " (if (find "." text) text (cat text ".0")) ", write it so"))
									((defq lib (conv-lib kind text))
										(found file node "conv" said " is the library's " lib ", lib/consts/numbers.inc"))
									((eql head "const")
										(. consts :update said (# (if %0 (push %0 node) (list node)))))
									((found file node "conv" said " is made each time it runs: (const " said
										") where it is used once, a +name where it is used often"))))
							((eql head "const"))
							((push todo (list kids (eql head "defq"))))))))
			nodes))
	(. consts :each (lambda (said nodes)
		(if (>= (length nodes) 3)
			(found file (reduce (# (if (< (second %1) (second %0)) %1 %0)) nodes (first nodes))
				"conv" said " " (str (length nodes))
				" times: a +name in a defq, of the file, the app or the library as far as it is used")))))

(defun check-glyph (file forms head)
	;(ui-buttons (0xea19 ...)): a glyph of the symbol font by its number,
	;drawn as nothing if the font has none, the +sym_ name is what is there
	(when (find head '("ui-title-bar" "ui-buttons"))
		(each! (lambda (form)
				(if (defq kids (tree-form? form))
					(each (lambda (kid)
							(and (eql (elem-get kid +tree_node_kind) :number)
								(num? (defq code (catch (str-to-num (elem-get kid +tree_node_body)) :nil)))
								(<= 0xe000 code 0xf8ff)
								(found file kid "glyph" (elem-get kid +tree_node_body) " is a glyph by its number, give its +sym_ name")))
						(forms-of kids))))
			(list forms) 1 -1)))

(defun check-empty (file forms head)
	;(f a () b): an empty list as a thing given to a call is run as a form,
	;and there is nothing to call. (list) is an empty list, '() too. Only a
	;function of the system: a macro, or a form, may take one as it is
	(and (. *root_names* :find head) (not (. *root_macros* :find head))
		(not (find head '("lambda" "#" "defun" "defmacro" "defmethod" "macro" "bind" "let" "let*"
					"cond" "condn" "case" "catch" "defq" "setq" "quote" "quasi-quote" "while" "if" "when" "unless")))
		(each! (lambda (arg)
				(and (defq inner (tree-form? arg)) (empty? (forms-of inner))
					(found file arg "empty" "() given to (" head ") is run, and calls nothing: (list) or '()")))
			(list forms) 1 -1)))

(defun check-made (file kids)
	;in a (defq), a + name and then a form that makes a list
	(defq kids (filter (# (not (find (elem-get %0 +tree_node_kind) '(:comment :blank)))) kids))
	(each (lambda (name val)
			(and (eql (elem-get name +tree_node_kind) :symbol) (starts-with "+" (elem-get name +tree_node_body))
				(defq inner (tree-form? val))
				(nempty? (defq inner (forms-of inner))) (eql (first (first inner)) :symbol)
				(find (third (first inner)) '("map" "filter" "list" "split" "range" "partition"))
				;(list quote x) is the quote of a list, which is the way to have one
				(nand (> (length inner) 1) (eql (first (second inner)) :symbol) (eql (third (second inner)) "quote"))
				(found file name "made" (elem-get name +tree_node_body) " is a list made by (" (third (first inner)) "), put in as a form where it is used, make it a *name*")))
		kids (rest kids)))

(defun check-inner (file forms head)
	;(const f), f a function this file makes inside another
	(and (eql head "const") (= (length forms) 2) (eql (first (second forms)) :symbol)
		(. *inner_defuns* :find (third (second forms)))
		(found file (second forms) "inner" (third (second forms))
			" is made inside a function, it is not there as the file is read, (const) has nothing to take")))

(defun enum-fields-of (forms)
	; (enum-fields-of forms) -> (node ...)
	;the names an (enum-bind name seq field ...) binds, each field's own, or
	;of one written (field pattern ...) its pattern's
	(defq out (list))
	(each! (lambda (field)
			(if (defq kids (tree-form? field))
				(each! (# (push out %0)) (list (forms-of kids)) 1 -1)
				(push out field)))
		(list forms) 3 -1)
	out)

(defun params-of (node)
	; (params-of node) -> (name ...)
	;the names a list of parameters gives, those in lists in it too
	(defq out (list) todo (list node))
	(while (defq node (pop todo))
		(cond
			((eql (elem-get node +tree_node_kind) :symbol)
				(unless (or (starts-with "&" (elem-get node +tree_node_body)) (eql (elem-get node +tree_node_body) "_")) (push out (elem-get node +tree_node_body))))
			((eql (elem-get node +tree_node_kind) :form) (each (# (push todo %0)) (elem-get node +tree_node_body)))))
	out)

(defun kind-of (node)
	; (kind-of node) -> :nil | "num" | "fixed" | "double" | "float"
	;the kind of number a thing is, where it can be seen: one written
	;there, a constant of lib/consts/numbers.inc, or an (n2d) or its like
	(and (defq kids (tree-form? node "const")) (= (length (defq forms (forms-of kids))) 2)
		(setq node (second forms)))
	(cond
		((defq kids (tree-form? node))
			(defq forms (forms-of kids))
			(and (= (length forms) 2) (eql (first (first forms)) :symbol)
				(defq at (find (third (first forms)) '("n2i" "n2q" "n2d" "n2f")))
				(elem-get '("num" "fixed" "double" "float") at)))
		((not (find (elem-get node +tree_node_kind) '(:number :symbol))) :nil)
		((empty? (defq text (elem-get node +tree_node_body))) :nil)
		((starts-with "+double_" text) "double")
		((starts-with "+float_" text) "float")
		((find text '("+fp_pi" "+fp_hpi" "+fp_2pi")) "fixed")
		((empty? (setq text (if (find (first text) "+-") (rest text) text))) :nil)
		((not (find (first text) "0123456789")) :nil)
		((number-kind? text) (case (to-lower (last text)) ("f" "float") ("q" "fixed") (:t "double")))
		((find "." text) "fixed")
		("num")))

(defun kind-made (node)
	; (kind-made node) -> :nil | (maker kind)
	;the vector a form makes, if it is seen to, through a (cap) or a (fill)
	(defq out :nil)
	(while (and node (defq kids (tree-form? node)))
		(setq node :nil)
		(defq forms (forms-of kids) head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
		(cond
			((not head))
			((defq at (find head '("nums" "bytes" "shorts" "ints" "fixeds" "path" "doubles" "floats")))
				(setq out (list head (elem-get '("num" "num" "num" "num" "fixed" "fixed" "double" "float") at))))
			((and (eql head "cap") (= (length forms) 3)) (setq node (third forms)))
			((and (eql head "fill") (> (length forms) 1)) (setq node (second forms)))))
	out)

(defun kind-names (forms deep)
	; (kind-names forms deep) -> fmap
	;the names given a vector that is seen to be made, each its (maker kind),
	;or :other for one that is given another thing too, or is what a function
	;takes. Those of the forms themselves, and, deep, of all in them
	(defq out (Fmap 11) todo (list forms)
		give (lambda (name made)
			(defq had (. out :find name))
			(. out :insert name (if (and made (or (not had) (and (list? had) (eql (second had) (second made))))) made :other))))
	(while (defq forms (pop todo))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(defq inner (forms-of kids) head (and (nempty? inner) (eql (first (first inner)) :symbol) (third (first inner))))
					(if deep (push todo inner))
					(cond
						((find head '("defq" "setq" "setd"))
							(each (# (and (= (length %0) 2) (eql (first (first %0)) :symbol)
									(give (third (first %0)) (kind-made (second %0)))))
								(partition (rest inner) 2)))
						((and (find head '("defun" "defmacro" "defmethod")) (> (length inner) 2))
							(each (# (give %0 :nil)) (params-of (third inner))))
						((and (find head '("lambda" "bind")) (> (length inner) 1))
							(each (# (give %0 :nil)) (params-of (if (eql (first (defq names (second inner))) :quoted)
								(third names) names)))))))
			forms))
	out)

(defun check-kind (file top)
	;(fixeds 1 2), (push (nums) 1.0): nothing is changed into another kind,
	;so what is put in is the bits of the number, 1 a fixed of 0.00002. By
	;what is written there, and, of a name, by what it is given in the form
	;at the top it is in, else by what is given it at the top
	(defq forms (forms-of top) globals (kind-names forms :nil))
	(each (lambda (form)
			(defq names (kind-names (list form) :t) todo (list form))
			(while (defq node (pop todo))
				(when (defq kids (tree-form? node))
					(defq inner (forms-of kids) n (length inner)
						head (and (> n 0) (eql (first (first inner)) :symbol) (third (first inner)))
						at (cond
							((not head) :nil)
							((defq made (kind-made node)) (if (find head '("cap" "fill")) 2 1))
							((= n 1) :nil)
							((find head '("push" "elem-set" "elem-erase" "elem-erase2" "fill"))
								(defq to (second inner) made (if (eql (first to) :symbol)
										(or (. names :find (third to)) (. globals :find (third to)))
										(kind-made to)))
								(if (eql head "push") 2 3))))
					(each (# (push todo %0)) inner)
					;what a (cap) has is a length, and so is the second of a (fill)
					(if (eql head "fill") (setq at 3))
					(and at made (list? made) (nql head "cap") (< at n)
						(each! (lambda (arg)
								(and (defq kind (kind-of arg)) (nql kind (second made))
									(found file arg "kind" (node-text arg) " is a " kind ", and "
										(if (eql (first made) "ints") "an " "a ") (first made) " is of a "
										(second made) " each: it is put in by its bits, as it is")))
							(list inner) at n)))))
		forms))

(defun defqs-of (forms)
	; (defqs-of forms) -> (name ...)
	;the names a (defq) makes in these forms, and in the forms in them, but
	;not in a (lambda) or a (#) there, whose names are its own
	(defq out (list) todo (list forms))
	(while (defq nodes (pop todo))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(defq inner (forms-of kids)
						head (and (nempty? inner) (eql (first (first inner)) :symbol) (third (first inner))))
					(cond
						((find head '("lambda" "#" "defun" "defmacro" "macro")))
						((eql head "defq")
							(each! (# (and (= (logand (!) 1) 1) (eql (elem-get %0 +tree_node_kind) :symbol) (push out (elem-get %0 +tree_node_body)))) (list inner) 1 -1)
							(push todo (rest inner)))
						((push todo inner)))))
			nodes))
	out)

;a camelCase name is a lowercase letter straight before a capital, rowCount;
;not opt_C, a capital after a _, nor PNG-load, whose capitals are an acronym,
;by the +char_class_lower and +char_class_upper of lib/text/charclass.inc

(defun camel? (name)
	; (camel? name) -> :nil | :t
	;is a lowercase character with a capital straight after it: rowCount is,
	;opt_C, Vec3-q and PNG-load are not
	(some (# (and (bfind %0 +char_class_lower) (bfind %1 +char_class_upper))) name (rest name)))

(defun value-callable? (val)
	; (value-callable? val) -> :nil | :t
	;a (defq) or (setq) value that is a callable given a name: (lambda ...),
	;(# ...), (const ...) or a bare symbol
	(cond
		((eql (first val) :symbol) :t)
		((eql (first val) :form)
			(and (nempty? (defq inner (forms-of (tree-form? val))))
				(eql (first (first inner)) :symbol)
				(find (third (first inner)) '("lambda" "#" "const"))))
		(:t :nil)))

(defun name-fault (file node name callable)
	;a name of the kinds check-names looks at: a _ in a callable's, a - in a
	;variable's, camelCase of any of them
	(cond
		((and callable (find "_" name))
			(found file node "names" name " is the name of a callable with a _, only a variable has an _"))
		((and (not callable) (find "-" name))
			(found file node "names" name " is a variable with a -, a variable is snake_case"))
		((camel? name)
			(found file node "names" name " is camelCase, a variable is snake_case, callable code kebab-case"))))

(defun check-names (file forms head)
	;a _ in the name a (defun) or (defmacro) makes, a - in a parameter of one
	;or of a (lambda), a - in a name a (defq) or (setq) makes, unless it is
	;given a callable, and camelCase of any of them. Not a VP function's name,
	;a path, class/array/get_cap, which is never looked at, nor what is named
	;for a class, an acronym or a flag, Tween, PNG-load, opt_C
	(cond
		((find head '("defun" "defmacro"))
			(when (and (> (length forms) 2) (eql (first (second forms)) :symbol)
					(not (found? (defq name (third (second forms))) "/")))
				(name-fault file (second forms) name :t)
				(each (# (name-fault file (third forms) %0 :nil)) (params-of (third forms)))))
		((eql head "lambda")
			(when (> (length forms) 1) (each (# (name-fault file (second forms) %0 :nil)) (params-of (second forms)))))
		((find head '("defq" "setq"))
			;the names it makes are 1, 3 and on, each with the value after it
			(each! (# (and (= (logand (!) 1) 1) (< (inc (!)) (length forms))
					(eql (elem-get %0 +tree_node_kind) :symbol) (not (found? (elem-get %0 +tree_node_body) "/"))
					(not (value-callable? (elem-get forms (inc (!)))))
					(name-fault file %0 (third %0) :nil)))
				(list forms) 1 -1))))

(defun uses-of (body)
	; (uses-of nodes) -> (used made)
	;the names used in some forms, not as the first thing of a form,
	;which is a call, and the names made in them: the parameters of a
	;(lambda) there, and what a (defq) or a (bind) names
	(defq used (list) made (list) todo (list body))
	(while (defq nodes (pop todo))
		(defq forms (forms-of nodes)
			head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
		(cond
			((find head '("lambda" "macro"))
				(if (> (length forms) 1) (each (# (push made %0)) (params-of (second forms)))))
			((eql head "defq")
				(each! (# (and (= (logand (!) 1) 1) (eql (elem-get %0 +tree_node_kind) :symbol) (push made (elem-get %0 +tree_node_body)))) (list forms) 1 -1))
			((and (eql head "bind") (> (length forms) 1) (eql (first (second forms)) :quoted))
				(each (# (push made %0)) (params-of (third (second forms)))))
			((eql head "enum-bind")
				(each (lambda (field) (each (# (push made %0)) (params-of field))) (enum-fields-of forms))))
		(each (lambda (form)
				(cond
					((eql (elem-get form +tree_node_kind) :form) (push todo (elem-get form +tree_node_body)))
					;the first thing of a form is a call. A name of the system
					;there is bound to its function as the code is read, any
					;other is looked for when it is called, as a variable is
					((and (eql (elem-get form +tree_node_kind) :symbol) (or (> (!) 0) (not head) (not (. *root_names* :find (elem-get form +tree_node_body)))))
						(push used (elem-get form +tree_node_body)))))
			forms))
	(list used made))

(defun check-again (file forms head)
	;(defun main () (defq kept ...) (defun take () ... kept ...) ... (defq
	;kept ...)): the second is to the name take has, not a new one
	(when (and (eql head "defun") (> (length forms) 3))
		(defq body (slice forms 3 -1))
		(each (lambda (node)
				(when (and (defq kids (tree-form? node "defun")) (> (length (defq inner (forms-of kids))) 3))
					(bind '(used made) (uses-of (slice inner 3 -1)))
					(defq own (cat made (params-of (third inner)))
						before (defqs-of (slice body 0 (!))) after (defqs-of (slice body (inc (!)) -1)) said (list))
					(each (# (and (find %0 before) (find %0 after) (not (find %0 own)) (not (find %0 said))
								(push said %0)
								(found file node "again" "(" (third (second inner)) ") uses " %0
									", which a (defq) after it makes again, it is that one it has from then on")))
						used)))
			body)))

(defun check-global (file region exported)
	;a *name* made by a (defq) at the top of a module and not exported,
	;used in a function of it: a name that is not a function is looked for
	;when the function runs, and the module's names are gone by then
	(defq own (list))
	(each (lambda (k)
			(defq f (forms-of k))
			(and (nempty? f) (eql (first (first f)) :symbol) (eql (third (first f)) "defq")
				(each (lambda (n)
						(and (odd? (!)) (eql (elem-get n +tree_node_kind) :symbol) (> (length (elem-get n +tree_node_body)) 2)
							(starts-with "*" (elem-get n +tree_node_body)) (ends-with "*" (elem-get n +tree_node_body))
							(not (. exported :find (elem-get n +tree_node_body)))
							(push own (elem-get n +tree_node_body))))
					f)))
		region)
	(when (nempty? own)
		(each (lambda (k)
				(defq f (forms-of k))
				(when (and (nempty? f) (eql (first (first f)) :symbol) (find (third (first f)) '("defun" "defmacro" "defmethod")))
					(defq todo (list (rest k)))
					(while (defq nodes (pop todo))
						(each (lambda (n)
								(and (eql (elem-get n +tree_node_kind) :symbol) (find (elem-get n +tree_node_body) own)
									(found file n "global" (elem-get n +tree_node_body) " of the module, not exported, is looked for when the function runs, and is gone by then"))
								(if (defq sub (tree-form? n)) (push todo sub)))
							nodes))))
			region)))

(defun check-unquote (file top)
	;(env-push) (defun f () ...) (defun g () `(... ,f ...)) (export-symbols
	;'(g)) (env-pop): f is not there when g runs. Of each module of a file,
	;its functions that are not exported, and a , before one of them, or
	;before (const one), anywhere in it
	(defq forms (forms-of top) in :nil region (list) exported (Fset 31) quoted_all :t)
	(each (lambda (node)
			(when (defq kids (tree-form? node))
				(defq inner (forms-of kids)
					head (and (nempty? inner) (eql (first (first inner)) :symbol) (third (first inner))))
				(cond
					((eql head "env-push") (setq in :t region (list) exported (Fset 31) quoted_all :t))
					((and in (eql head "env-pop"))
						(and quoted_all (pfind checks "global") (check-global file region exported))
						(when quoted_all
							(defq own (Fset 31))
							(each (lambda (k)
									(defq f (forms-of k))
									(and (> (length f) 1) (eql (first (first f)) :symbol) (eql (third (first f)) "defun")
										(eql (first (second f)) :symbol) (not (. exported :find (third (second f))))
										(. own :insert (third (second f)))))
								region)
							(each (lambda (k)
									(defq todo (list k))
									(while (defq nodes (pop todo))
										(each (lambda (n)
												(defq next (if (< (inc (!)) (length nodes)) (elem-get nodes (inc (!)))))
												;,f is one symbol, , (const f) a , and a form, and so are
												;,(f x) and ~(f x), a call of it as the form is made
												(defq name (cond
														((nql (elem-get n +tree_node_kind) :symbol) :nil)
														((and (> (length (elem-get n +tree_node_body)) 1) (starts-with "," (elem-get n +tree_node_body))) (slice (elem-get n +tree_node_body) 1 -1))
														((nand next (find (elem-get n +tree_node_body) '("," "~"))) :nil)
														((and (eql (elem-get n +tree_node_body) ",") (defq nk (tree-form? next "const")))
															(defq nf (forms-of nk))
															(and (> (length nf) 1) (eql (first (second nf)) :symbol) (third (second nf))))
														((defq nk (tree-form? next))
															(defq nf (forms-of nk))
															(and (nempty? nf) (eql (first (first nf)) :symbol) (third (first nf))))))
												(and name (. own :find name) (pfind checks "unquote")
													(found file n "unquote" "," name " in a backquote of the module, not exported, is looked for when the form is made, and is gone by then"))
												;a (static-qq) is made as it is read, while the module is there
												(and (defq sub (tree-form? n)) (not (tree-form? n "static-qq")) (not (tree-form? n "static-qqp"))
													(push todo sub)))
											nodes)))
								region))
						(setq in :nil))
					((and in (find head '("export-symbols" "export-classes")))
						(if (and (> (length inner) 1) (eql (first (second inner)) :quoted) (defq list_kids (tree-form? (third (second inner)))))
							(each (# (if (eql (elem-get %0 +tree_node_kind) :symbol) (. exported :insert (elem-get %0 +tree_node_body)))) (forms-of list_kids))
							(setq quoted_all :nil)))
					(in (push region kids)))))
		forms))

(defun check-cut (file forms head)
	;(slice (str x) 0 200): how long the string of a thing is, is not known
	;here, and one shorter than the end given is not_valid_index
	(and (eql head "slice") (= (length forms) 4)
		(defq inner (tree-form? (second forms) "str"))
		(eql (first (third forms)) :number) (eql (third (third forms)) "0")
		(eql (first (elem-get forms 3)) :number) (> (str-to-num (third (elem-get forms 3))) 0)
		(found file (second forms) "cut" "a (str ) cut to " (third (elem-get forms 3))
			" is an error if it is shorter, (min " (third (elem-get forms 3)) " (length s))")))

;the ! form of an iterator: before it, its name, and after the sequences,
;what comes before the start and end
(defq *bang_of* (scatter (Fmap 11) "each" '("" "each!" "") "map" '("" "map!" "")
		"some" '("" "some!" " :nil") "every" '("" "some!" " :t")
		"notany" '("not (" "some!" " :nil") "notevery" '("not (" "some!" " :t")
		"filter" '("" "filter!" "") "reduce" '("" "reduce!" "")))

;an iterator of its own, from the end
(defq *back_of* (scatter (Fmap 11) "each" "reach" "map" "rmap" "some" "rsome"
		"reduce" "rreduce" "filter" "rfilter"))

(defun copy-part (node)
	; (copy-part node) -> :nil | (seq "start end" empty_ok)
	;a (slice x s e), a (rest x) or a (most x), what is cut and the part
	;of it, and whether an empty one was not an error, as the ! form is
	(cond
		((and (defq kids (tree-form? node "slice")) (= (length (defq forms (forms-of kids))) 4))
			(list (second forms) (cat (node-text (third forms)) " " (node-text (elem-get forms 3))) :nil))
		((and (defq kids (tree-form? node "rest")) (= (length (defq forms (forms-of kids))) 2))
			(list (second forms) "1 -1" :t))
		((and (defq kids (tree-form? node "most")) (= (length (defq forms (forms-of kids))) 2))
			(list (second forms) "0 -2" :t))
		((and (defq kids (tree-form? node "reverse")) (= (length (defq forms (forms-of kids))) 2))
			(list (second forms) "-1 0" :nil))))

(defun check-reverse (file forms head)
	;the reverse of a part is the part taken from its end: one copy, not two
	(when (and (eql head "reverse") (= (length forms) 2)
			(defq part (copy-part (second forms)))
			(not (tree-form? (second forms) "reverse")))
		(bind '(seq range empty) part)
		(defq ends (split range " "))
		(found file (second forms) "reverse" "(reverse) of a part is one copy more, (slice "
			(node-text seq) " " (second ends) " " (first ends) ")"
			(if empty ", and if it can be empty it is an error" ""))))

(defun check-width (file forms head)
	;(char) of a width written there that it does not make
	(and (eql head "char") (= (length forms) 3)
		(nempty? (defq text (node-text (third forms))))
		(every (# (find %0 "0123456789")) text)
		(not (<= 1 (str-to-num text) 8))
		(found file (third forms) "width" "(char x " text
			") makes no more than 8 bytes, of 1 to 8")))

(defun check-copy (file forms head)
	;an iterator given only copies of the one part of its sequences
	(when (and (defq bang (. *bang_of* :find head))
			(defq seqs (cond
					((eql head "filter") (if (= (length forms) 3) (list (third forms))))
					((eql head "reduce") (if (= (length forms) 4) (list (third forms))))
					;a list of parameters (map) is no call of it
					((> (length forms) 2) (slice forms 2 -1))))
			(nempty? seqs)
			(defq parts (map (const copy-part) seqs))
			(every (const identity) parts)
			(every (# (eql (second %0) (second (first parts)))) parts))
		(bind '(before name after) bang)
		(if (eql head "reduce") (setq after (cat " " (node-text (elem-get forms 3)))))
		(defq range (second (first parts)) names (join (map (# (node-text (first %0))) parts) " "))
		(found file (first seqs) "copy" "(" head ") of copies of the part " range ", "
			(if (and (eql range "-1 0") (defq back (. *back_of* :find head)))
				(cat "(" back " f " names (if (eql head "reduce") (cat " " (node-text (elem-get forms 3))) "") ")")
				(cat "(" before name " f " (if (eql head "filter") names (cat "(list " names ")")) after " " range
					(if (eql before "") ")" "))")))
			", (!) is then the index in the whole"
			(if (some (const third) parts) ", and if it can be empty it is an error" ""))))

;the iterators that take a function first, and its sequences after
(defq +iterators ''("each" "map" "some" "every" "notany" "notevery" "reach" "rmap" "rsome"
		"filter" "reduce" "rreduce" "each!" "map!" "some!" "filter!" "reduce!"))

(defun iter-body (node)
	; (iter-body node) -> :nil | nodes
	;the forms of the body of a function written there, (lambda (...) ...)
	;or (# ...), its parameters left out
	(when (defq kids (tree-form? node))
		(defq forms (forms-of kids))
		(cond
			((tree-form? node "#") (slice forms 1 -1))
			((and (tree-form? node "lambda") (> (length forms) 2)) (slice forms 2 -1)))))

(defun index-gets (body)
	; (index-gets body) -> (node ...)
	;each (elem-get x (!)) in the forms of a body, not in an iterator in
	;them, whose (!) is its own
	(defq out (list) todo (cat body))
	(while (defq node (pop todo))
		(when (defq kids (tree-form? node))
			(defq forms (forms-of kids)
				head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
			(cond
				((find head +iterators))
				((and (eql head "elem-get") (= (length forms) 3)
						(defq at (tree-form? (third forms) "!")) (= (length (forms-of at)) 1))
					(push out node))
				((reduce (const push) forms todo)))))
	out)

(defun names-in (node names)
	; (names-in node names) -> names
	;each symbol of a list of parameters or of a (bind) list, at any depth
	(defq todo (list node))
	(while (defq node (pop todo))
		(cond
			((eql (elem-get node +tree_node_kind) :symbol) (. names :insert (elem-get node +tree_node_body)))
			((defq kids (tree-form? node)) (reduce (const push) (forms-of kids) todo))))
	names)

(defun bound-in (node)
	; (bound-in node) -> fset
	;the names a function written there binds: its parameters, and what a
	;(defq), (setq), (bind) or (lambda) in it gives a name, at any depth
	(defq names (Fset 11) todo (list node))
	(while (defq node (pop todo))
		(when (defq kids (tree-form? node))
			(defq forms (forms-of kids)
				head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
			(cond
				((find head '("defq" "setq"))
					(each! (# (if (odd? (!)) (names-in %0 names) (push todo %0))) (list forms) 1 -1))
				((find head '("lambda" "bind"))
					(if (> (length forms) 1) (names-in (second forms) names))
					(reduce! (const push) (list forms) todo 2 -1))
				((eql head "enum-bind")
					(each (# (names-in %0 names)) (enum-fields-of forms))
					(if (> (length forms) 2) (push todo (third forms))))
				((reduce (const push) forms todo)))))
	names)

(defun check-index (file forms head)
	;(each (lambda (a) (f (elem-get b (!)))) as): b walked beside as, if
	;b is not made in the function each time round
	(when (and (find head +iterators) (> (length forms) 2) (defq body (iter-body (second forms))))
		(defq bound (bound-in (second forms)) text (node-text (second forms)))
		(each (lambda (node)
				(defq what (second (forms-of (elem-get node +tree_node_body))) x (node-text what))
				;one it may be shorter than, a (length) of it looked at, is not
				(unless (or (and (eql (first what) :symbol) (. bound :find x)) (found? text (cat "(length " x ")")))
					(found file node "index" "(elem-get " x " (!)) in the function of (" head
						"), give " x " to it beside the others, (" head " (lambda (... e) ...) ... " x ")"
						(if (ends-with "!" head) " in its list" ""))))
			(index-gets body))))

;what a (defq) gives a name, the form after it, if that is the last
;name of it
(defun last-defq (forms)
	(and (> (length forms) 2) (odd? (length forms))
		(eql (first (elem-get forms -3)) :symbol)
		(list (third (elem-get forms -3)) (last forms))))

(defun check-collect (file forms)
	;(defq out (list)) then (each (# (push out x)) seq): out is a (map)
	(each! (lambda (a b)
			(and (defq dkids (tree-form? a "defq"))
				(defq given (last-defq (forms-of dkids)))
				(defq made (tree-form? (second given) "list")) (= (length (forms-of made)) 1)
				(defq ekids (tree-form? b "each")) (= (length (defq eforms (forms-of ekids))) 3)
				(defq body (iter-body (second eforms))) (= (length body) 1)
				(defq pkids (tree-form? (first body) "push"))
				(= (length (defq pushed (forms-of pkids))) 3)
				(eql (first (second pushed)) :symbol) (eql (third (second pushed)) (first given))
				(found file b "collect" "(defq " (first given) " (list)) then (each) to (push " (first given)
					" x), it is (defq " (first given) " (map ... " (node-text (third eforms)) "))")))
		(list forms (slice forms 1 -1))))

(defun has-symbol? (nodes name)
	; (has-symbol? nodes name) -> :nil | :t
	;is that name anywhere in these, in the forms in them too
	(defq todo (list nodes) yes :nil)
	(while (and (not yes) (defq nodes (pop todo)))
		(each (lambda (node)
				(cond
					((and (eql (elem-get node +tree_node_kind) :symbol) (eql (elem-get node +tree_node_body) name)) (setq yes :t))
					((defq kids (tree-form? node)) (push todo kids))))
			nodes))
	yes)

(defun passes-on (body names)
	; (passes-on body names) -> :nil | name
	;the function a call gives these names, each in order and no more, if
	;one of the system, a native or a Lisp function bound as this is read:
	;not a macro or a special form, which are no function to be given, nor
	;one defined later, where a lambda's late look up is wanted
	(and (nempty? body) (eql (first (first body)) :symbol)
		(= (length body) (inc (length names)))
		(every (lambda (arg name) (and (eql (elem-get arg +tree_node_kind) :symbol) (eql (elem-get arg +tree_node_body) name)))
			(rest body) names)
		(defq f (third (first body)))
		(not (find f '("if" "cond" "condn" "while" "until" "case" "progn" "quote" "catch"
			"setq" "defq" "bind" "lambda" "macro")))
		(defq v (get (sym f)))
		(or (func? v) (and (list? v) (nempty? v) (eql (first v) (first (get 'swap)))))
		f))

(defun value-lost? (head forms node lost)
	; (value-lost? head forms node lost) -> :t | :nil
	;is what a node gives sure to be used by nothing: it is one of a body,
	;and not the last, or the last of one that is itself lost. The head is
	;of the form it is in, "top" of a file and "clause" of a (cond)'s
	(defq at (find node forms) from (. *body_at* :find head))
	(cond
		((or (nil? at) (nil? from) (< at from)) :nil)
		((find head '("while" "until" "times")) :t)
		;a clause gives what its (cond) does
		((find head '("cond" "condn")) lost)
		;the function given to one of these, what it gives
		((find head '("each" "each!" "reach")) (= at from))
		;an (if)'s second form is no part of the body that its else is
		((and (find head '("if" "ifn")) (= at from)) lost)
		((/= at (dec (length forms))) :t)
		((find head '("defun" "defmacro" "defmethod")) :nil)
		(lost)))

(defun check-style (file node forms head lost)
	;an (ifn) has the test of an (if) the other way about, and a (condn)
	;that of a (cond): what is said of the one is said of the other, with
	;the form that it is turned to the other of the pair too
	(defq other (if (eql head "if") "ifn" "if")
		;with no else: what runs a body when the test is so, and when it is not
		runs (if (eql head "if") "when" "unless") runs_not (if (eql head "if") "unless" "when"))
	(cond
		((and (find head '("if" "ifn")) (= (length forms) 3) (tree-form? (third forms) "progn"))
			(if (or lost (eql head "if"))
				(found file node "style" "(" head " tst (progn ...)) with no else is a (" runs ")")))
		;with an else it is the other of the pair. With none it is not: an
		;(ifn) with no else gives its test when that is not :nil, where an
		;(if) gives :nil, so it is the (when) or the (unless), and of an
		;(ifn) only where what it gives is lost
		((and (find head '("if" "ifn")) (> (length forms) 3) (tree-form? (second forms) "not"))
			(found file node "style" "(" head " (not tst) form else ...) is an (" other " tst form else ...)"))
		((and (find head '("if" "ifn")) (= (length forms) 3) (tree-form? (second forms) "not"))
			(if (or lost (eql head "if"))
				(found file node "style" "(" head " (not tst) form) with no else is a (" runs_not " tst form)")))
		;(when (and a b) form) is (and a b form), and so is an (if) of one
		;with no else: the (and) gives the last of its tests if every one
		;before is so, and :nil if not, as the (when) does of its one form
		((and (find head '("when" "if")) (= (length forms) 3) (tree-form? (second forms) "and"))
			(found file node "style" "(" head " (and ...) form) is an (and ... form)"))
		;(not (or ...)) is (nor ...) and (not (and ...)) is (nand ...), the
		;one form and no (if) round it
		((and (eql head "not") (= (length forms) 2) (tree-form? (second forms) "or"))
			(found file node "style" "(not (or ...)) is a (nor ...)"))
		((and (eql head "not") (= (length forms) 2) (tree-form? (second forms) "and"))
			(found file node "style" "(not (and ...)) is a (nand ...)"))
		;(not (eql a b)) is (nql a b), and (not (= a b)) is (/= a b), of two
		;only: (/= a b c) is that all of them differ, not that some do
		((and (eql head "not") (= (length forms) 2) (tree-form? (second forms) "eql"))
			(found file node "style" "(not (eql ...)) is a (nql ...)"))
		((and (eql head "not") (= (length forms) 2) (defq inner (tree-form? (second forms) "="))
				(= (length inner) 3))
			(found file node "style" "(not (= a b)) is a (/= a b)"))
		;(elem-get s 0), 1, 2 and -2 are (first s), (second s), (third s) and
		;(last s), natives that say more and give :nil of a sequence too
		;short, where elem-get is an error
		;the tree reads -2 as a symbol, a - first
		((and (eql head "elem-get") (= (length forms) 3) (find (first (third forms)) '(:number :symbol))
				(defq at (find (third (third forms)) '("0" "1" "2" "-2"))))
			(found file node "style" "(elem-get s " (third (third forms)) ") is ("
				(elem-get '("first" "second" "third" "last") at) " s)"))
		;(nempty? (some ...)) of what can be :nil: :nil is a symbol, a string of
		;four characters, so nempty? of it is :t and empty? of it :nil
		((and (find head '("empty?" "nempty?")) (= (length forms) 2)
				(defq inner (tree-form? (second forms))) (nempty? inner) (eql (first (first inner)) :symbol)
				(find (third (first inner)) '("some" "find" "rfind" "load" "mail-read-timeout")))
			(found file node "style" "(" head " (" (third (first inner)) " ...)) of :nil is "
				(if (eql head "empty?") ":nil" ":t") ", :nil a string: ask the value itself"))
		;a lock's key given as a call is read as (key timeout): (with-read-lock
		;(second args) ...) has the key second and the timeout args, and fails
		((and (find head '("with-read-lock" "with-write-lock")) (> (length forms) 2)
				(defq spec (tree-form? (second forms))) (nempty? spec)
				(eql (first (first spec)) :symbol) (. *root_names* :find (third (first spec))))
			(found file node "style" "(" head " (" (third (first spec))
				" ...) body) reads the call as (key timeout): name the key first"))
		;a catch's handler has the error as %0 to %7, there is no _ now
		((and (eql head "catch") (= (length forms) 3) (has-symbol? (list (third forms)) "_"))
			(found file node "style" "a (catch form handler)'s handler reads _: the error is %0,"
				" its text, and %1 to %7 its parts"))
		((and (find head '("cond" "condn")) (= (length forms) 2) (eql (first (second forms)) :form))
			(found file node "style" "a (" head ") of one clause"))
		;a lambda that gives a function its args as it has them, each in
		;order and no more, is that function, called for each element once
		;more, and a function of any number of args held to that number. Its
		;caller gives it as many as it takes, and the function itself is
		;given the same, however many it takes: (passes-on). One that gives
		;fewer than it is given is left, the function may take more
		((and (eql head "#") (= (length forms) 2) (defq body (tree-form? (second forms)))
				(defq f (passes-on body (map! (lambda (&ignore) (cat "%" (str (!)))) '() 0 (max 0 (dec (length body)))))))
			(found file node "style" "(# (" f
				(apply (const cat) (push (map! (lambda (&ignore) (cat " %" (str (!)))) '() 0 (dec (length body))) ""))
				")) is (const " f "), or " f " where it is a local"))
		;the same written longhand, (lambda (a b) (f a b)), its parameters plain
		;names, given each in order and no more
		((and (eql head "lambda") (= (length forms) 3) (defq params (tree-form? (second forms)))
				(every (lambda (p) (and (eql (elem-get p +tree_node_kind) :symbol) (not (starts-with "&" (elem-get p +tree_node_body))))) params)
				(defq body (tree-form? (third forms)))
				(defq f (passes-on body (map (const third) params))))
			(defq said (apply (const cat) (push (map (lambda (p) (cat " " (elem-get p +tree_node_body))) params) "")))
			(found file node "style" "(lambda (" (trim said) ") (" f said
				")) is (const " f "), or " f " where it is a local"))))

(defun doc-words (text)
	; (doc-words text) -> (word ...)
	;the things of a call as a comment writes it, (name a (b c) d | e [f]):
	;the name, then each thing it is given. A list in it is one thing, and
	;so is a choice of two, a | b
	(defq words (list) word (list) depth 0)
	(each (lambda (c)
			(cond
				((eql c "(") (if (> (++ depth) 1) (push word c)))
				((eql c ")") (if (> (-- depth) 0) (push word c)))
				((and (eql c " ") (<= depth 1))
					(when (nempty? word) (push words (apply (const cat) word)) (setq word (list))))
				((push word c))))
		text)
	(if (nempty? word) (push words (apply (const cat) word)))
	;a | and what is after it are of the thing before
	(defq out (list) skip :nil)
	(each (lambda (w)
			(cond
				((eql w "|") (setq skip :t))
				(skip (setq skip :nil))
				((push out w))))
		words)
	out)

(defun check-doc (file node forms head nodes at)
	(when (and (find head '("defun" "defmacro")) (> (length forms) 2)
			(eql (first (second forms)) :symbol) (eql (first (third forms)) :form)
			(nempty? (defq said (tree-said node nodes at)))
			(starts-with "(" (defq line (trim-start (third (first said)) " ;")))
			(nempty? (defq to (substr line " -> "))))
		;what it says it is called with, up to the -> and inside its brackets
		(defq words (doc-words (slice line 0 (first (first (first to)))))
			name (third (second forms)))
		(when (nempty? words)
			(defq takes (filter (# (nql (first %0) :quoted)) (forms-of (third (third forms))))
				;what must be given: what is before an & of the definition,
				;and before a [ or a ... of the comment
				need (ifn (some (# (and (eql (elem-get %0 +tree_node_kind) :symbol) (starts-with "&" (elem-get %0 +tree_node_body)) (!))) takes)
					(length takes))
				says (ifn (some! (# (if (or (starts-with "[" %0) (starts-with "..." %0) (starts-with "{" %0)) (dec (!)))) (list words) :nil 1 -1)
					(dec (length words))))
			(cond
				((nql (first words) name)
					(found file (first said) "doc" "says (" (first words) " ...), this is (" name " ...)"))
				;fewer than it must be given. Or more, of one that takes no more:
				;what a &rest or an &optional takes may be named one by one
				((or (< says need) (and (> says need) (= need (length takes))))
					(found file (first said) "doc" "(" name ") is said to take " (str says) ", it takes " (str need)))))))

(defun check-enum (file node forms)
	;(enums +name base (enum a b size)): +name_size is how many there are
	(each! (lambda (line)
			(when (defq fields (tree-form? line "enum"))
				(each! (lambda (field)
						(and (eql (elem-get field +tree_node_kind) :symbol) (eql (elem-get field +tree_node_body) "size")
							(found file field "enum" "a field named size is the (enums)'s own count of its fields")))
					(list (forms-of fields)) 1 -1)))
		(list forms) 1 -1))

(defun defuns-of (top)
	; (defuns-of top)
	;the functions made in a tree, into *defuns*: what each takes, and the
	;names it makes with a (defq) of its own, not in a function it has
	;inside it. Either is what a function it is given finds, if it uses
	;that name
	(defq scan (list top))
	(while (defq nodes (pop scan))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(push scan kids)
					(defq forms (forms-of kids))
					(and (> (length forms) 2) (eql (first (first forms)) :symbol) (eql (third (first forms)) "defun")
						(eql (first (second forms)) :symbol) (eql (first (third forms)) :form)
						;one that calls what it is given by (callback f env ...) runs it
						;in that env, the caller's, and its own names are not had
						(not (has-symbol? kids "callback"))
						(. *defuns* :insert (third (second forms))
							(cat (params-of (third forms)) (defqs-of (slice forms 3 -1)))))))
			nodes)))

(defun import-defuns (path)
	; (import-defuns path) -> fmap
	;the functions of a file another imports, read the once by this task:
	;a file is imported by many, and was read again for each
	(unless (defq got (. *import_defuns* :find path))
		(defq keep *defuns*)
		(setq *defuns* (Fmap 31))
		(if (defq in (file-stream path)) (defuns-of (first (tree-read in))))
		(. *import_defuns* :insert path (setq got *defuns*))
		(setq *defuns* keep))
	got)

(defun imports-of (file top)
	; (imports-of file top) -> (path ...)
	;the files a file imports, at its top, those that are there
	(defq out (list))
	(each (lambda (node)
			(when (defq kids (tree-form? node "import"))
				(defq forms (forms-of kids))
				(and (> (length forms) 1) (eql (first (second forms)) :string1)
					(str? (defq path (read-form (third (second forms)))))
					(str? (setq path (path-whole path file)))
					(/= 0 (age path)) (push out path))))
		(forms-of top))
	out)

(defun check-capture (file forms head)
	;(fn ... (lambda (a) (... x ...)) ...) where fn, of this file or one it
	;imports, has a parameter x: the x the lambda has when fn calls it is fn's
	(when (defq theirs (. *defuns* :find head))
		(each! (lambda (arg)
				(when (and (defq kids (tree-form? arg)) (nempty? (defq inner (forms-of kids)))
						(eql (first (first inner)) :symbol) (find (third (first inner)) '("lambda" "#")))
					(bind '(used made) (uses-of kids))
					(defq taken (list))
					(each (# (and (find %0 theirs) (not (find %0 made)) (not (find %0 taken)) (push taken %0))) used)
					(each (# (found file arg "capture" %0 " in the function given to (" head ") is a name of (" head "), it is that one it has")) taken)))
			(list forms) 1 -1)))

(defun hash-used (node)
	; (hash-used node) -> :nil | nums
	;of a (# ...), the %n in it, as root.inc's (#) makes it: it takes one for
	;each that is in it, %1 alone is one, none of no %n at all; called with
	;another number is an error. A (# ) inside it has its own. :nil if not
	;one, or if a part of it is put in as it is made, ,x or ~x in a macro:
	;what that part has in it is not here to be seen, and it may be the %n
	(when (and (defq kids (tree-form? node)) (nempty? (defq inner (forms-of kids)))
			(eql (first (first inner)) :symbol) (eql (third (first inner)) "#"))
		(defq todo (list kids) used (list) known :t)
		(while (and known (defq nodes (pop todo)))
			(each (lambda (form)
					(cond
						((eql (elem-get form +tree_node_kind) :symbol)
							(defq name (elem-get form +tree_node_body))
							(cond
								((find (first name) ",~") (setq known :nil))
								((and (starts-with "%" name) (> (length name) 1) (<= 0 (defq n (str-to-num (slice name 1 -1))) 9)
										(find (second name) "0123456789"))
									(unless (find n used) (push used n)))))
						((and (eql (elem-get form +tree_node_kind) :form)
								(nand (nempty? (defq in (forms-of (elem-get form +tree_node_body)))) (eql (first (first in)) :symbol) (eql (third (first in)) "#")))
							(push todo (elem-get form +tree_node_body)))))
				nodes))
		(if known used)))

(defun hash-arity (node)
	; (hash-arity node) -> :nil | num
	(if (defq used (hash-used node)) (length used)))

(defun check-gap (file node)
	;(# (f %1)): it takes those it has in the order of their numbers, so %1
	;with no %0 is what it is given first, whatever is meant by the number
	(and (defq used (hash-used node)) (some! (# (not (find (!) used))) '() :nil 0 (reduce (const max) used 0))
		(found file node "args" "a (# ) with a %n missing takes those it has in order, the first it is given is the lowest of them, (lambda (x y) ...)")))

(defun check-args (file forms head)
	;(map (# (f)) seq): a (# ) takes one a %n in it, none of no %n, and
	;what it is given to is known to call it with so many.
	;Only where that is known: an iterator an element of each of its
	;sequences, (reduce) and (sort) two, the :each of a map or a set only
	;of none, a map gives two and a set one. Chris, who had asked of this
	;rule "how do you know
	;what will call it ?": "if there are cases we can spot and we see they
	;are wrong, then by all means let's spot them"
	(defq calls :nil at (cond
			((find head '("each" "map" "filter" "some" "every" "notany" "notevery" "reach" "rmap"))
				(when (> (length forms) 2) (setq calls (- (length forms) 2)) 1))
			((find head '("reduce" "rreduce")) (when (> (length forms) 2) (setq calls 2) 1))
			((eql head "lines!") (if (> (length forms) 2) 1))
			;one with a ! is given its sequences in a list, which may have none in it
			((find head '("each!" "map!" "some!" "filter!"))
				(and (> (length forms) 2) (defq kids (tree-form? (third forms)))
					(> (length (defq seqs (forms-of kids))) 1) (eql (first (first seqs)) :symbol) (eql (third (first seqs)) "list")
					(progn (unless (eql head "filter!") (setq calls (dec (length seqs)))) 1)))
			((eql head "sort") (when (> (length forms) 2) (setq calls 2) 2))
			;the :each of a map or a set, every one of them calls it with what it
			;holds, a map's two and a set's one, which is not here to be seen
			((and (eql head ".") (> (length forms) 3) (eql (first (third forms)) :keysym) (eql (third (third forms)) ":each"))
				(setq head ". :each") 3)))
	(and at (defq arity (hash-arity (elem-get forms at)))
		(cond
			((= arity 0)
				(found file (elem-get forms at) "args" "a (# ) with no %0 in it takes nothing, and (" head
					") calls it with something, (lambda (x) ...)"))
			((and calls (/= arity calls))
				(found file (elem-get forms at) "args" (cat "a (# ) of " (str arity) " %n takes " (str arity) ", and (") head
					(cat ") calls it with " (str calls) ", (lambda (" (join (map! (# (elem-get '("x" "y" "z" "w") (min (!) 3))) '() 0 calls) " ") ") ...)"))))))

(defun check-held (file forms head)
	;(when (create-stdio) ...): the stdio is the value of the test and no more
	(unless (find head '("defq" "setq" "bind"))
		(each (lambda (form)
				(and (defq inner (tree-form? form "create-stdio")) (= (length (forms-of inner)) 1)
					(found file form "held" "a (create-stdio) that is not kept in a name is let go of at once, (defq stdio (create-stdio))")))
			forms)))

;the classes, their parents and the kinds of their methods, as
;lib/files/info.inc keeps them, the first time a .vp is looked at. As it
;was saved, not made again if out of date: it is made again by reading
;every .vp, which here goes wrong, and what a class comes from seldom
;changes. With none, nothing is said
(defq *class_db* :nil +check_class_db "lib/files/class_db.tre")

(defun class-above? (above cls)
	;:t if above is cls or a class it comes from
	(defq at cls)
	(while (and at (nql at above) (defq entry (. *class_db* :find at)))
		(setq at (. entry :find :parent))
		(if (eql at :nil) (setq at :nil)))
	(eql at above))

(defun method-kind (cls meth)
	;the kind of a method, of the class or the first above it that has it
	(defq at cls kind :nil)
	(while (and at (not kind) (defq entry (. *class_db* :find at)))
		(if (defq m (.-> entry (:find :methods) (:find meth)))
			(setq kind (. m :find :type))
			(setq at (. entry :find :parent))))
	kind)

(defun check-self (file top)
	(unless *class_db*
		(setq *class_db* (ifn (with-read-lock +check_class_db
					(if (defq check_db_stream (file-stream +check_class_db)) (tree-load check_db_stream))) (Emap))))
	(defq cls :nil meth :nil)
	(each (lambda (node)
			(when (defq kids (tree-form? node))
				(defq forms (forms-of kids)
					head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
				(cond
					((and (eql head "def-method") (> (length forms) 2))
						(setq cls (sym (third (second forms))) meth (sym (third (third forms)))))
					((eql head "def-func-end") (setq cls :nil))
					(cls ;every form in it, those inside others too
						(defq todo (list kids))
						(while (defq nodes (pop todo))
							(defq fs (forms-of nodes)
								h (and (nempty? fs) (eql (first (first fs)) :symbol) (third (first fs))))
							(and (eql h "call") (> (length fs) 3)
								(eql (first (second fs)) :keysym) (eql (first (third fs)) :keysym)
								(eql (sym (third (third fs))) meth)
								(eql (first (elem-get fs 3)) :quoted)
								(defq args (tree-form? (third (elem-get fs 3))))
								(nempty? (defq afs (forms-of args))) (eql (third (first afs)) ":r0")
								(class-above? (defq above (sym (third (second fs)))) cls)
								(defq kind (method-kind above meth)) (nql kind :static)
								(found file (first nodes) "self" "(call " (str above) " " (str meth)
									") in " (str cls) " " (str meth) " goes by the vtable of :r0, to this method again: s-call or d-call"))
							(each (# (if (defq k (tree-form? %0)) (push todo k))) nodes))))))
		top))

;what each file gives as a name, (structure), (enums) and (defq) of a
;+name at its top, and what it imports, read the once by this task
(defq *provides* (Fmap 31) *root_provides* :nil *shared_names* :nil *vp_plus* :nil)

(defun plus-made (top)
	; (plus-made top) -> ((name node) ...)
	;the + names any (defq) in a tree gives, at any depth
	(defq out (list) todo (list top))
	(while (defq nodes (pop todo))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(push todo kids)
					(defq forms (forms-of kids))
					(and (nempty? forms) (eql (first (first forms)) :symbol) (eql (third (first forms)) "defq")
						(each! (# (and (odd? (!)) (eql (elem-get %0 +tree_node_kind) :symbol) (starts-with "+" (elem-get %0 +tree_node_body))
									(push out (list (third %0) %0))))
							(list forms) 1 -1))))
			nodes))
	out)

(defun vp-plus-table ()
	; (vp-plus-table) -> fmap
	;of every .vp file of the tree, the + names its (defq)s give, each name
	;to the files that give it, made the once
	(unless *vp_plus*
		(setq *vp_plus* (Fmap 101))
		(each (lambda (path)
				(defq file (if (starts-with "./" path) (slice path 2 -1) path))
				(when (defq in (file-stream file))
					(each (lambda ((name &ignore))
							(defq had (. *vp_plus* :find name))
							(cond
								((not had) (. *vp_plus* :insert name (list file)))
								((not (find file had)) (push had file))))
						(plus-made (first (tree-read in))))))
			(files-all-source '(".vp"))))
	*vp_plus*)

(defun check-vpname (file top)
	;a + name this .vp file's (defq) gives that another .vp file's gives
	(defq file (if (starts-with "./" file) (slice file 2 -1) file) table (vp-plus-table))
	(each (lambda ((name node))
			(when (nempty? (defq others (filter (# (nql %0 file)) (ifn (. table :find name) (list)))))
				(found file node "vpname" name " is given by a (defq) in " (join others ", ")
					" as well: read by the one assembler task the second is of the first's value, give it a prefix of this file's own")))
		(plus-made top)))

(defun provides-of (path)
	; (provides-of path) -> (prefixes names imports)
	(unless (defq got (. *provides* :find path))
		(defq prefixes (list) names (list) top :nil)
		(if (defq in (file-stream path)) (setq top (first (tree-read in))))
		(when top
			(each (lambda (node)
					(when (defq kids (tree-form? node))
						(defq forms (forms-of kids)
							head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
						(cond
							((and (find head '("structure" "enums")) (> (length forms) 1)
									(eql (first (second forms)) :symbol) (starts-with "+" (third (second forms))))
								(push prefixes (third (second forms))))
							((eql head "defq")
								;the names of a (defq) are 1, 3, 5 and on
								(each! (# (and (odd? (!)) (eql (elem-get %0 +tree_node_kind) :symbol) (starts-with "+" (elem-get %0 +tree_node_body)) (push names (elem-get %0 +tree_node_body))))
									(list forms) 1)))))
				(forms-of top)))
		(. *provides* :insert path (setq got (list prefixes names (if top (imports-of path top) (list))))))
	got)

(defun provides-from (paths)
	; (provides-from paths) -> (prefixes names files)
	;what those files give, and every file they import, at any depth, and
	;those files
	(defq prefixes (list) names (list) seen (Fset 31) todo (cat paths))
	(while (defq path (pop todo))
		(unless (. seen :find path)
			(. seen :insert path)
			(bind '(p n i) (provides-of path))
			(each (# (push prefixes %0)) p)
			(each (# (push names %0)) n)
			(each (# (push todo %0)) i)))
	(list prefixes names seen))

(defun root-provides ()
	; (root-provides) -> (prefixes names files)
	;what every task has from root.inc, worked out the once
	(unless *root_provides* (setq *root_provides* (provides-from (list "class/lisp/root.inc"))))
	*root_provides*)

(defun left-by (path)
	; (left-by path) -> (name ...)
	;what a file leaves in the environment it is read into: its functions,
	;its macros and the names its (defq)s give, at its top, and those of a
	;module, one with an (env-push), only if it exports them
	(defq out (list) pushed :nil)
	(if (defq in (file-stream path))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(defq forms (forms-of kids) head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
					(cond
						((eql head "env-push") (setq pushed :t))
						((find head '("export-symbols" "export-classes"))
							(defq todo (list (rest forms)))
							(while (defq nodes (pop todo))
								(each (# (cond
											((eql (first %0) :symbol) (push out (third %0)))
											((eql (first %0) :quoted) (push todo (list (third %0))))
											((defq inner (tree-form? %0)) (push todo inner)))) nodes)))
						((find head '("defun" "defmacro"))
							(unless pushed (push out (third (second forms)))))
						((and (eql head "defq") (not pushed))
							(each! (# (and (odd? (!)) (eql (first %0) :symbol) (push out (third %0))))
								(list forms) 1)))))
			(forms-of (first (tree-read in)))))
	out)

(defun shared-names ()
	; (shared-names) -> (names files)
	;what the apps of a desktop share, service/gui/shared.inc, that is no
	;app's to define, and the files that give it, worked out the once
	(unless *shared_names*
		(defq files (third (provides-from +gui_shared)) names (Fset 101))
		(. files :each (lambda (file) (each (# (. names :insert %0)) (left-by file))))
		(setq *shared_names* (list names files)))
	*shared_names*)

;what each file names, a function, a macro, a class, an ffi, or a name it
;binds, anywhere in it, and what it imports, read the once by this task:
;what a call there may be of, (check-unbound)
(defq *names_of* (Fmap 31) +unbound_data ''("enums" "structure" "bits" "static-q" "static-qq"
		"static-qqp" "macrobind" "lists" "raise" "import" "import-cmd" "import-from" "ffi"
		"export-symbols" "export-classes" "quote" "quasi-quote")
	+unbound_defs ''("defun" "defmacro" "redefun" "redefmacro")
	;a file run by another that gives it names it does not import: the
	;tests by the tests command, the diagrams by make docs, the parts of
	;the assembler in the env it makes, the translator's to the VP spec
	;and bind tests in the env they compile in. And what is not to be looked at
	+unbound_context ''(("tests/lib/asm/vp_spec.lisp" "tests/suite.inc" "lib/trans/vp.inc")
		("tests/lib/asm/boot_image.lisp" "tests/suite.inc" "lib/trans/vp.inc")
		("tests/" "tests/suite.inc" "tests/bench.inc")
		("docs/diagrams/" "lib/cwb/diagram.inc" "cmd/make.lisp")
		("service/gui/" "sys/lisp.inc" "class/lisp.inc" "gui/lisp.inc" "service/gui/app_impl.lisp")
		("cmd/make.lisp" "lib/asm/class.inc")
		("lib/asm/" "lib/asm/func.inc" "lib/asm/class.inc" "lib/asm/boot_image.inc")
		("lib/trans/" "lib/asm/func.inc" "lib/asm/class.inc")
		("apps/desktop/docs/handlers/" "apps/desktop/docs/app.lisp")
		("apps/demos/flight/fleet.inc" "apps/demos/flight/app_impl.lisp"))
	+unbound_skip ''("tests/scratch/" "deps/")
	+unbound_methods ''("defmethod" "defabstractmethod" "deffimethod" "defgetmethod" "defsetmethod" "defproxymethod"))

(defun scratch? (file)
	;a file of a folder that is not held to the checks, tests/scratch/, and
	;deps/, the sources and docs of other projects
	(if (starts-with "./" file) (setq file (slice file 2 -1)))
	(some (# (starts-with %0 file)) +unbound_skip))

(defun head-of (inner)
	(and (nempty? inner) (eql (first (first inner)) :symbol) (third (first inner))))

(defun names-of (path)
	; (names-of path) -> (names imports prefixes)
	;names a set, prefixes what a name made by a macro begins with
	(unless (defq got (. *names_of* :find path))
		(defq names (list) more (list) top (if (defq in (file-stream path)) (first (tree-read in))) todo (if top (list top) (list)))
		(while (defq nodes (pop todo))
			(each (lambda (node)
					(when (defq kids (tree-form? node))
						(push todo kids)
						(defq inner (forms-of kids) head (head-of inner) n (length inner))
						(cond
							((not head))
							;a name made by a macro, (sym (cat "edit-" n)): what it begins
							;with, any name that does may be one
							((and (eql head "sym") (> n 1) (defq made (tree-form? (second inner)))
									(defq made (forms-of made)) (> (length made) 1)
									(find (head-of made) '("cat" "str")) (eql (first (second made)) :string1))
								(defq prefix (read-form (third (second made))))
								(and (str? prefix) (nempty? prefix) (push names (cat "prefix " prefix))))
							((and (find head +unbound_defs) (> n 2))
								(if (eql (first (second inner)) :symbol) (push names (third (second inner))))
								(each (# (push names %0)) (params-of (third inner))))
							((and (eql head "defclass") (> n 2))
								(when (eql (first (second inner)) :symbol)
									(push names (third (second inner)))
									(push names (cat (third (second inner)) "?")))
								(each (# (push names %0)) (params-of (third inner))))
							((and (find head +unbound_methods) (> n 2)) (each (# (push names %0)) (params-of (third inner))))
							((and (eql head "lambda") (> n 1)) (each (# (push names %0)) (params-of (second inner))))
							((and (eql head "ffi") (> n 2) (eql (first (third inner)) :symbol)) (push names (third (third inner))))
							((find head '("defq" "setq" "setd"))
								(each! (# (and (odd? (!)) (eql (elem-get %0 +tree_node_kind) :symbol) (push names (elem-get %0 +tree_node_body)))) (list inner) 1))
							((and (eql head "bind") (> n 1) (eql (first (second inner)) :quoted))
								(each (# (push names %0)) (params-of (third (second inner)))))
							((and (find head '("let" "let*")) (> n 1) (defq binds (tree-form? (second inner))))
								(each (# (if (defq b (tree-form? %0)) (each (# (push names %0)) (params-of (first (forms-of b))))))
									(forms-of binds)))
							;an import anywhere, in a function or a catch, what it names may
							;be called after it
							((and (find head '("import" "include")) (> n 1) (eql (first (second inner)) :string1)
									(str? (defq to (read-form (third (second inner)))))
									(str? (setq to (path-whole to path))) (/= 0 (age to)))
								(push more to))
							;(raise :field (sym val) ...), a name for each, the field's
							;without its colon, the sym of a pair
							((eql head "raise")
								(each! (lambda (arg)
										(cond
											((eql (elem-get arg +tree_node_kind) :keysym)
												(push names (rest (elem-get arg +tree_node_body))))
											((and (defq pair (tree-form? arg)) (nempty? (defq pair (forms-of pair)))
													(eql (first (first pair)) :symbol))
												(push names (third (first pair))))))
									(list inner) 1)))))
				nodes))
		(defq known (Fset (max 1 (/ (length names) 4))) made (list))
		(each (# (if (starts-with "prefix " %0) (push made (slice %0 7 -1)) (. known :insert %0))) names)
		(. *names_of* :insert path (setq got (list known more made))))
	got)

(defun names-from (paths)
	; (names-from paths) -> ((fset ...) (prefix ...))
	;what those files name, and every file they import, at any depth, a set
	;of each file. They are not put into one: a file asks after a few names,
	;and those it may be given are some thousands, put in anew for each file
	(defq sets (list) prefixes (list) seen (Fset 31) todo (cat paths))
	(while (defq path (pop todo))
		(unless (. seen :find path)
			(. seen :insert path)
			(bind '(n i p) (names-of path))
			(push sets n)
			(each (# (push prefixes %0)) p)
			(each (# (push todo %0)) i)))
	(list sets prefixes))

(defun check-unbound (file top)
	;(f ...) where f is no function, macro or name of the system, nor named
	;by this file or anything it imports at any depth: a call of nothing,
	;the app would not start. Only for a file that stands by itself
	;the context by the path from the root, ./ or not as it was given
	(defq at (if (starts-with "./" file) (slice file 2 -1) file)
		context (some (# (if (starts-with (first %0) at) (rest %0))) +unbound_context)
		asked (Fmap 31) todo (list top))
	(bind '(sets prefixes) (names-from (cat (list file "class/lisp/root.inc") (ifn context (list)))))
	;is a name one of any of them, looked for the once
	(defun known? (name)
		(defq said (. asked :find name))
		(unless said
			(. asked :insert name (setq said (if (or (some (# (. %0 :find name)) sets)
				(some (# (starts-with %0 name)) prefixes)) :yes :no))))
		(eql said :yes))
	(while (defq nodes (pop todo))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(defq inner (forms-of kids) head (head-of inner) n (length inner))
					(and head (not (. *root_all* :find head))
						(not (find (first head) ":+%&.,~'`0123456789"))
						(not (known? head))
						(found file (first inner) "unbound" head " is called, and is no function or macro of the system, of this file, or of what it imports"))
					(cond
						((not head) (push todo inner))
						((find head +unbound_data))
						((find head +unbound_defs) (push todo (slice inner (min n 3) -1)))
						((find head +unbound_methods) (push todo (slice inner (min n 3) -1)))
						((eql head "defclass") (push todo (slice inner (min n 4) -1)))
						((eql head "lambda") (push todo (slice inner (min n 2) -1)))
						;(enum-bind +name seq field ...), its fields names it binds
						((eql head "enum-bind") (push todo (slice inner (min n 2) (min n 3))))
						((find head '("let" "let*"))
							(and (> n 1) (defq binds (tree-form? (second inner)))
								(each (# (if (defq b (tree-form? %0)) (push todo (rest (forms-of b))))) (forms-of binds)))
							(push todo (slice inner (min n 2) -1)))
						((find head '("cond" "condn"))
							(each! (# (if (defq c (tree-form? %0)) (push todo (forms-of c)))) (list inner) 1))
						((find head '("case" "pcase"))
							(if (> n 1) (push todo (list (second inner))))
							(each! (# (if (defq c (tree-form? %0)) (push todo (rest (forms-of c))))) (list inner) (min n 2)))
						((push todo (rest inner))))))
			nodes)))

(defun check-root-struct (file forms)
	;(structure +x ...) where root.inc's imports have a +x already: a task
	;that has both can not tell them apart, and one of fields in other
	;places is a field redefined
	(bind '(prefixes & files) (root-provides))
	(and (> (length forms) 1) (eql (first (second forms)) :symbol)
		(starts-with "+" (defq name (third (second forms))))
		(find name prefixes) (not (. files :find file))
		(found file (second forms) "struct" "(structure " name ") is one of root.inc's imports too, use that one or name this for its app")))

(defun provided? (field prov)
	; (provided? field prov) -> :t | :nil
	(bind '(prefixes names) prov)
	(or (find field names) (some (# (starts-with (cat %0 "_") field)) prefixes)))

(defun check-struct (file forms head prov)
	;(getf msg +x_field) (setf msg +x_field v) (setf-> msg (+x_field v) ...)
	;where nothing this file can see gives +x_field
	(defq fields (cond
			((find head '("getf" "setf")) (if (> (length forms) 2) (list (third forms))))
			((eql head "setf->") (map! (# (if (defq k (tree-form? %0)) (first (forms-of k)))) (list forms) 2 -1))))
	(each (lambda (field)
			(and field (eql (elem-get field +tree_node_kind) :symbol) (starts-with "+" (defq name (elem-get field +tree_node_body)))
				(find "_" name) (not (provided? name prov))
				(found file field "struct" name " is given by no (structure) or (enums) this file imports, import where it is made")))
		(ifn fields (list))))

;do the work on a file
(defun check-override (file top)
	;a (defun) or (defmacro) at the top of a file of a name root.inc
	;gives every task, or a desktop its apps, and a (defq) of a +name of
	;the desktop's, not of a file those import themselves
	(bind '(names files) (shared-names))
	(unless (or (. (third (root-provides)) :find file) (. files :find file))
		(each (lambda (node)
				(when (and (defq kids (tree-form? node))
						(> (length (defq forms (forms-of kids))) 1)
						(eql (first (first forms)) :symbol)
						(eql (first (second forms)) :symbol))
					(defq head (third (first forms)) name (third (second forms)))
					(cond
						((find head '("defun" "defmacro"))
							(cond
								((. *root_names* :find name)
									(found file node "override" "(" head " " name ") of a name every task has from root.inc,"
										" it is refused as the file is read: another name, or a redefun"))
								((. names :find name)
									(found file node "override" "(" head " " name ") of a name a desktop's apps share, service/gui/shared.inc,"
										" it is refused there as the file is read: another name"))))
						((eql head "defq")
							(each! (# (and (odd? (!)) (eql (first %0) :symbol) (starts-with "+" (third %0)) (. names :find (third %0))
									(found file %0 "override" (third %0) " is a name a desktop's apps share, service/gui/shared.inc,"
										" the (defq) is refused there: another name")))
								(list forms) 1 -1)))))
			top)))

(defun check-layout (file)
	;the tree's text is laid out one way: a line indented by tabs, never a
	;space in place of one or after them, nothing after its last character
	;but its line feed, no carriage return, and the file ended by a line
	;feed. A line begun inside a string is the string's and its indent let
	;be, and one that ends inside a string keeps its spaces. A line's
	;string state is read as (check-scan) reads it
	(when (and (defq text (load file)) (nempty? text))
		(defq state :text line_count 0)
		(lines! (lambda (line)
				(defq at (list :layout (setq line_count (inc (!)))) len (length line))
				(if (find (const (char 13)) line)
					(found file at "layout" "a carriage return, the tree's lines end with a line feed alone"))
				(and (eql state :text) (< (defq i (bskip (const (char 9)) line 0)) len)
					(eql (elem-get line i) " ") (< (bskip (const (cat (char 9) " ")) line i) len)
					(found file at "layout" (if (= i 0) "indented by spaces" "a space in the indent after its tabs")
						", the tree indents with tabs"))
				(and (or (nql state :text)
						(and (< (defq c (bskipn +char_class_opens line 0)) len)
							(nql (elem-get line c) ";")))
					(setq state (third (tokenize-line line state))))
				(and (eql state :text) (> len 0) (find (last line) (const (cat (char 9) " ")))
					(found file at "layout" "a space or a tab at the end of the line"))
				:nil)
			(string-stream text))
		(if (nql (last text) (const (char 10)))
			(found file (list :layout line_count) "layout" "the file does not end with a line feed"))))

(defun doc-bullet? (line i)
	; (doc-bullet? line i) -> :t | :nil
	;an item of a list at i of a doc's line: a * or a -, or a number and a
	;point, then a space or a tab
	(defq len (length line) j (bskip +char_class_digit line i))
	(and (< (inc j) len)
		(if (> j i) (eql (elem-get line j) ".") (find (elem-get line j) "*-"))
		(bfind (elem-get line (inc j)) +char_class_white_space)
		:t))

(defun check-bullets (file)
	;a doc's every item of a list, a sub-item's too, has a blank line
	;before it, as the tree's docs are laid out; one that follows a heading
	;may stand under it. Its code blocks are let be
	(when (defq text (load file))
		(defq code :nil prev "")
		(lines! (lambda (line)
				(defq i (bskip +char_class_white_space line 0))
				(cond
					((starts-with "```" (slice line i -1)) (setq code (not code)))
					((and (not code) (doc-bullet? line i)
							(< (bskip +char_class_white_space prev 0) (length prev)) (not (starts-with "#" prev)))
						(found file (list :bullets (inc (!))) "bullets"
							"an item of a list with no blank line before it, the tree's docs have one before each")))
				(setq prev line)
				:nil)
			(string-stream text))))

(defun check-scan (file top)
	;a form at the top that (files-scan) looks for begins its line, and a
	;( that begins a line inside a form is not of a head (tree-read) is
	;given: (files-scan) of the default heads, includes of what is
	;defined, make docs of the structures, take a line that begins with a
	;( to be a form at the top. A line's string state is read only when a
	;" or { is before any ; on it, or it is in a string, as they read it
	(defq starts (Fset 31) state :text todo (list top) seen (Fset 31))
	(when (defq in (file-stream file))
		(lines! (lambda (line)
				(and (eql state :text) (eql (first line) "(") (. starts :insert (inc (!))))
				(and (or (nql state :text)
						(and (< (defq c (bskipn +char_class_opens line 0)) (length line))
							(nql (elem-get line c) ";")))
					(setq state (third (tokenize-line line state))))
				:nil)
			in))
	;the first form that opens on a line is the one its ( begins
	(while (defq nodes (pop todo))
		(each (lambda (node)
				(when (defq kids (tree-form? node))
					(and (not (. seen :find (defq line (elem-get node +tree_node_line))))
						(. seen :insert line)
						(defq forms (forms-of kids))
						(eql (first (first forms)) :symbol)
						(find (third (first forms)) +tree_heads)
						(cond
							;a VP function's body is at the top, a (defq) of it too
							((and (eql nodes top) (not (. starts :find line))
									(find (third (first forms)) +scan_kinds))
								(found file node "scan" "(" (third (first forms))
									") at the top does not begin its line, (tree-read) of heads does not see it"))
							;in VP a label begins its line, inside the function that
							;makes it, lib/trans/x86_64.vp's (x64-body) say
							((and (nql nodes top) (. starts :find line) (not (ends-with ".vp" file)))
								(found file node "scan" "(" (third (first forms))
									") begins a line inside a form, (tree-read) of heads takes it for one at the top"))))
					(push todo kids)))
			nodes)))

(defun work-doc (file)
	;a doc, its bullets alone asked of it, read under its lock as a source
	;file is
	(defq locked :nil)
	(with-read-lock (file (const (* 60 +second)))
		(setq locked :t)
		(when (pfind checks "bullets")
			(defq *found* (list))
			(check-bullets file)
			(each (# (print (second %0))) (sort *found* (# (- (first %0) (first %1)))))))
	(unless locked (print file " (0) lock: not checked, its read lock was not had in a minute")))

(defun work-source (file)
	;The file is read as a tree, and every form of it looked at, those
	;inside others too. A list of the lists of nodes still to look at, no
	;function here calls itself. Read under its lock, waited for as long as a
	;busy node may take to give it, and a file it is not had for is said,
	;not passed over as if nothing were wrong with it (2026-11-21: a Pi of
	;one node under the whole suite said nothing of three files)
	(defq locked :nil)
	(with-read-lock (file (const (* 60 +second)))
		(setq locked :t)
		(when (defq in (file-stream file))
			;what is found, and the lines it is not to be said of. A fault of a
			;check of its own is said of the file as one more, so check never
			;stops, and the test of the tree finds it
			(defq *found* (list) off (Fset 11))
			(catch (progn
				(defq whole (tree-read in) top (first whole) todo (list (list top "top" :t))
					;a shader is asked only what holds of its language
					is_shader (ends-with ".shader" file)
					checks (if is_shader (apply (const pset) (filter (# (pfind checks %0)) +check_shader)) checks)
					;the functions of this file, and what each takes
					*defuns* (Fmap 31) *inner_defuns* (Fset 11) inner_scan (list top))
				;the functions made inside another, (defun) not at the top of the file
				(while (defq nodes (pop inner_scan))
					(each (lambda (node)
							(when (defq kids (tree-form? node))
								(push inner_scan kids)
								(defq forms (forms-of kids))
								(and (nql nodes top) (> (length forms) 1) (eql (first (first forms)) :symbol)
									(eql (third (first forms)) "defun") (eql (first (second forms)) :symbol)
									(. *inner_defuns* :insert (third (second forms))))))
						nodes))
				(if (or (pfind checks "unquote") (pfind checks "global")) (check-unquote file top))
				;a file that stands by itself: a program, or a module
				(and (pfind checks "unbound") (not (ends-with ".vp" file))
					(or (ends-with ".lisp" file) (some (# (tree-form? %0 "env-push")) (forms-of top)))
					(check-unbound file top))
				(and (pfind checks "self") (ends-with ".vp" file) (check-self file top))
				(if (pfind checks "scan") (check-scan file top))
				(if (pfind checks "layout") (check-layout file))
				(and (pfind checks "conv") (not (ends-with ".vp" file)) (check-conv file top))
				(and is_shader (pfind checks "halves") (check-halves file top))
				(if (pfind checks "coded") (check-coded file top))
				(if (pfind checks "twice") (check-twice file top))
				(and (pfind checks "time") (not (ends-with ".vp" file)) (check-time file top))
				(and (pfind checks "fields") (not (ends-with ".vp" file)) (check-fields file top))
				(and (pfind checks "kind") (not (ends-with ".vp" file)) (check-kind file top))
				(if (pfind checks "override") (check-override file top))
				(and (pfind checks "vpname") (ends-with ".vp" file) (check-vpname file top))
				;brackets that do not pair: the file does not load at all, and
				;if it is one a task is started from, nothing says so
				(when (pfind checks "bracket")
					(if (> (second whole) 0)
						(push *found* (list 0 (cat file " (1) bracket: " (str (second whole)) " not closed by the end of the file"))))
					(if (> (third whole) 0)
						(push *found* (list 0 (cat file " (1) bracket: " (str (third whole)) " that close nothing")))))
				;what the file can see of structures and constants, its own, what it
				;imports at any depth, and what every task has from root.inc
				(defq prov (when (and (pfind checks "struct") (not (ends-with ".vp" file))
							;a module stands by itself, a part of a file, as an app's
							;actions.inc, has what the file it is put in has
							(some (# (tree-form? %0 "env-push")) (forms-of top)))
						(bind '(p n &ignore) (provides-from (list file)))
						(list (cat p (first (root-provides))) (cat n (second (root-provides))))))
				(when (pfind checks "capture")
					;the functions of the files it imports, and its own after, which
					;are the ones a name is had of if both have it
					(each (lambda (path) (. (import-defuns path) :each (# (. *defuns* :insert %0 %1))))
						(imports-of file top))
					(defuns-of top))
				(while (defq entry (pop todo))
					(task-slice)
					;the nodes in a form, its head and if what it gives is lost
					(bind '(nodes in_head in_lost) entry)
					(defq quoted :nil in_forms (forms-of nodes))
					(each (lambda (node)
							(defq at (!) was quoted)
							;a thing with a quote before it is a list, or code that is
							;being made: it is not looked at, nor what is in it
							(setq quoted (and (eql (elem-get node +tree_node_kind) :symbol)
									(= (bskip +char_class_quote (elem-get node +tree_node_body) 0) (length (elem-get node +tree_node_body)))))
							(if was (setq node (list :quoted (elem-get node +tree_node_line))))
							;a comment that begins ;check off, nothing is said of its
							;line or of the next: a test of the very thing, say
							(when (and (eql (elem-get node +tree_node_kind) :comment) (starts-with ";check off" (elem-get node +tree_node_body)))
								(. off :insert (elem-get node +tree_node_line))
								(. off :insert (inc (elem-get node +tree_node_line))))
							;a name by itself, not in any form, at the top of a file: a
							;bracket closed a form before its end, and what was to be
							;the rest of it is now run by itself
							(and (pfind checks "stray") (eql nodes top) (eql (elem-get node +tree_node_kind) :symbol) (not quoted) (not was)
								(= 0 (bskip +char_class_quote (elem-get node +tree_node_body) 0))
								(found file node "stray" "a name by itself at the top of the file, " (elem-get node +tree_node_body)
									", was a form closed before its end ?"))
							(if (pfind checks "zero") (check-zero file node))
							(if (pfind checks "number") (check-number file node))
							(and is_shader (pfind checks "places") (check-places file node))
							(when (defq kids (tree-form? node))
								(defq forms (forms-of kids) lost (value-lost? in_head in_forms node in_lost)
									head (and (nempty? forms) (eql (first (first forms)) :symbol) (third (first forms))))
								(push todo (list kids (if (find in_head '("cond" "condn")) "clause" (ifn head "")) lost))
								(when head
									(if (pfind checks "progn") (check-progn file forms head))
									(if (pfind checks "class") (check-class file forms head))
									(if (pfind checks "shadow") (check-shadow file forms head))
									(and (pfind checks "const") (eql head "defq") (check-const file kids))
									(and (pfind checks "early") (eql head "defq") (check-early file kids))
									(and (pfind checks "made") (eql head "defq") (check-made file kids))
									(if (pfind checks "inner") (check-inner file forms head))
									(if (pfind checks "eqlist") (check-eqlist file forms head))
									(if (pfind checks "ignore") (check-ignore file forms head))
									(if (pfind checks "param") (check-param file forms head))
									(if (pfind checks "names") (check-names file forms head))
									(if (pfind checks "called") (check-called file forms head))
									(if (pfind checks "empty") (check-empty file forms head))
									(if (pfind checks "past") (check-past file forms head))
									(if (pfind checks "shift") (check-shift file forms head))
									(if (pfind checks "def") (check-def file forms head))
									(if (pfind checks "char") (check-char file forms head))
									(if (pfind checks "glyph") (check-glyph file forms head))
									(if (pfind checks "again") (check-again file forms head))
									(if (pfind checks "cut") (check-cut file forms head))
									(if (pfind checks "copy") (check-copy file forms head))
									(if (pfind checks "index") (check-index file forms head))
									(if (pfind checks "collect") (check-collect file forms))
									(if (pfind checks "reverse") (check-reverse file forms head))
									(if (pfind checks "width") (check-width file forms head))
									(if (pfind checks "style") (check-style file node forms head lost))
									(if (pfind checks "doc") (check-doc file node forms head nodes at))
									(and (pfind checks "enum") (eql head "enums") (check-enum file node forms))
									(if (pfind checks "capture") (check-capture file forms head))
									(if (pfind checks "held") (check-held file forms head))
									(if (pfind checks "args") (check-args file forms head))
									(and (pfind checks "args") (eql head "#") (check-gap file node))
									(and prov (find head '("getf" "setf" "setf->")) (check-struct file forms head prov))
									(and (pfind checks "struct") (eql head "structure") (check-root-struct file forms)))))
						nodes)))
				(progn (push *found* (list 0 (cat file " (0) fault: check stopped in this file, " (str %0)))) :t))
			;in the order of the lines they are on
			(each (lambda ((line text)) (unless (. off :find line) (print text)))
				(sort *found* (# (- (first %0) (first %1)))))))
	(unless locked (print file " (0) lock: not checked, its read lock was not had in a minute")))

(defun work (file)
	;a doc, or a source file
	(if (ends-with ".md" file) (work-doc file) (work-source file)))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_j 0 opt_c :nil args (options stdio usage)))
		;a pset, each check's name is a string of the code, its str_hashslot
		;says where it is after the first look, and (pfind) of a pset gives
		;the key back, (pfindi) makes a num of where it is
		(defq checks (apply (const pset) (if opt_c (filter (# (find %0 +check_names)) (split opt_c ",")) (cat +check_names)))
			;the names of the system, what a function, a macro or a form is
			;bound to in the environment every task starts with
			*root_names* (Fset 101) *root_macros* (Fset 31) *root_all* (Fset 101)
			;the code of each +char_ name, +char_lf 10
			*char_codes* (Fmap 31)
			;the functions of each file imported, as read, (import-defuns)
			*import_defuns* (Fmap 31))
		(each (lambda ((name val))
				;as the Syntax class sorts them: a function of VP, of Lisp, a macro
				(defq is_macro (macro-func? val))
				(. *root_all* :insert (str name))
				(if (or (func? val) (lambda-func? val) is_macro) (. *root_names* :insert (str name)))
				(if is_macro (. *root_macros* :insert (str name)))
				(and (num? val) (starts-with "+char_" (str name)) (. *char_codes* :insert (str name) val)))
			(tolist *root_env*))
		;of those of stdin, not the scratch folder's
		(defq jobs (options-files args))
		(if (empty? (rest args)) (setq jobs (filter (# (not (scratch? %0))) jobs)))
		;only source files, a folder the source files in it at any depth,
		;less the scratch folder's
		(setq jobs (reduce (lambda (out f)
					(if (some (# (ends-with %0 f)) +check_exts)
						(push out f)
						(reduce (# (if (scratch? %1) %0 (push %0 %1))) (files-all f +check_exts) out)))
				jobs (list)))
		;each batch reads what its files import the once, so many small ones
		;read the same over and over: the whole tree on one node was 46 s by
		;40 and 21 all in one
		(farm-files (cat (first args) (if opt_c (cat " -c " opt_c) "")) jobs opt_j (# (each (const work) %0)) :nil 40)))
