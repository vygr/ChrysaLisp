(import "lib/task/options.inc")
(import "lib/task/cmd.inc")
(import "lib/text/tree.inc")
(import "lib/files/info.inc")
(import "tests/suite.inc")

(defq usage `(
(("-h" "--help")
"Usage: tca [options] [path] ...

    options:
        -h --help: this help info.
        -v --verbose: every function, the private ones too, and
            how each is tested.
        -s --summary: only the line of counts of each file.
        -t --tests path: go by this test module, not by those
            that assure the file.
        -j --jobs num: max files per batch, default 0, as suits.

    Test coverage analysis. Has each public function, macro,
    class and method of a source file a test? Those that have
    none are listed, and a line of counts for the file. A file
    no module assures is said to have no test module, whatever
    is in it, and one whose module is only :t is said to be so.

    What is public is what a module exports, and the methods of
    a class it exports. Of a file that exports nothing it is all
    it defines at the top level, but of a program, a .lisp with a
    main, only that main. Every function of a .vp file is.

    The tests of a file are the modules that assure it, as the
    tests command has it: tests/lib/math/bsp.lisp is that of
    lib/math/bsp. A function is

        tested, if a module of the file calls it in a check,
            in the form of an (assert-eq) or its like or in a
            (test-cases), or in a function of the module's own
            that is called there. The call is what says what
            is tested, there is no other name or mark for it.
        only used, if a module names it, but in no check.
        only reached, if it is neither, but what is uses it, or
            what that uses, in the files those modules assure,
            or if it is called as the file is loaded.
        not tested, if it is none of these.

    It reads the source and runs nothing. So a function that is
    tested may have paths no test takes, and one that is reached
    may never be called. What is not tested by the file's own
    modules may be by another's. A method goes by its name, of
    whatever class it is.

    A native, of a .vp file, is tested or used if a name (ffi)
    gives it is, and reached by the natives that call it.

    It is for making a test module better. What tests runs does
    not go by it.

    If no paths given on command line
    then will take paths from stdin.")
(("-v" "--verbose") ,(opt-flag 'opt_v))
(("-s" "--summary") ,(opt-flag 'opt_s))
(("-t" "--tests") ,(opt-str 'opt_t))
(("-j" "--jobs") ,(opt-num 'opt_j))
))

;a thing a file defines: its names, what it can be used by, the first the
;one it is shown as; what it uses, a set of names; how it is tested; the
;class a method is in; and is it to be used from outside the file
(enums +tca_def 0
	(enum names kind line file uses how class public))
(enums +tca_how 0
	(enum none reached used tested))

(defq
	+tca_how_text ''("not tested" "only reached" "only used" "tested")
	;the forms that define a thing, and what it is called. A native is of
	;two, the function in its .vp and the name (ffi) gives it. An emitter is
	;a function of the assembler's, that writes the code of others: it is
	;gone through and not shown
	+tca_kinds (scatter (Lmap)
		"defun" "function" "redefun" "function"
		"defmacro" "macro" "redefmacro" "macro"
		"defclass" "class"
		"defmethod" "method" "deffimethod" "method" "defproxymethod" "method"
		"defgetmethod" "method" "defsetmethod" "method")
	;what of a VP file names a method of a class
	+tca_calls ''("call" "jump" "fn-bind" "f-path" "f-bind")
	;a use here is no use, it is the names that are public
	+tca_exports ''("export-symbols" "export-classes" "export")
	*tca_files* (Fmap 101) *tca_groups* (Fmap 31) *tca_classes* :nil *tca_bound* :nil)

(defun tca-name (node)
	; (tca-name node) -> :nil | str
	;the name a node gives, with no quote before it
	(if (find (elem-get node +tree_node_kind) '(:symbol :keysym))
		(if (nempty? (defq name (trim-start (elem-get node +tree_node_body) (const (char-class "'`,~"))))) name)))

(defun tca-path (node file)
	; (tca-path node file) -> :nil | path
	;the path a string or a (path-to-absolute) or a (cat *app_root*) gives
	(cond
		((eql (elem-get node +tree_node_kind) :string1) (trim (elem-get node +tree_node_body) "\q"))
		((and (or (defq kids (tree-form? node "path-to-absolute")) (setq kids (tree-form? node "cat")))
				(eql (first (last kids)) :string1))
			(defq path (trim (third (last kids)) "\q"))
			(path-whole (if (starts-with "./" path) path (cat "./" path)) file))))

(defun tca-native (class method)
	; (tca-native class method) -> :nil | (path kind)
	;the function that is a VP method, as the class database has it
	(unless *tca_classes* (setq *tca_classes* (files-classes-info)))
	(and class method (starts-with ":" class) (starts-with ":" method)
		(defq entry (. *tca_classes* :find (sym class)))
		(setq entry (.-> entry (:find :methods) (:find (sym method))))
		(list (str (. entry :find :function)) (. entry :find :type))))

(defun tca-plain (path)
	; (tca-plain path) -> path
	;with no ./ before it, as the suite has them
	(if (starts-with "./" path) (slice path 2 -1) path))

(defun tca-use (uses name)
	(if name (. uses :insert name)))

(defun tca-symbols (nodes uses)
	; (tca-symbols nodes uses)
	;every symbol there is in the nodes, at any depth, put in uses
	(defq todo (cat nodes))
	(while (defq node (pop todo))
		(case (elem-get node +tree_node_kind)
			(:form (each (# (push todo %0)) (elem-get node +tree_node_body)))
			(:symbol (tca-use uses (tca-name node))))))

(defun tca-check? (word)
	; (tca-check? word) -> :t | :nil
	;is it the head of a check, tests/suite.inc
	(and word (or (starts-with "assert-" word) (eql word "test-cases"))))

(defun tca-gather (nodes tested used helpers)
	; (tca-gather nodes tested used helpers)
	;what a test module names: in a check, put in tested, else in used. A
	;:key is a method where it is called as one, or where a function of
	;helpers, a set, the module's own, is given it to try
	(defq todo (map (# (list %0 used)) nodes))
	(while (defq item (pop todo))
		(bind '(node uses) item)
		(case (elem-get node +tree_node_kind)
			(:form
				(task-slice)
				(defq kids (filter (# (not (find (elem-get %0 +tree_node_kind) '(:blank :comment)))) (elem-get node +tree_node_body))
					word (if (nempty? kids) (tca-name (first kids))) uses (if (tca-check? word) tested uses))
				(when word
					(if (eql (first (first kids)) :keysym) (tca-use uses word))
					(and (find word '("." ".super" ".?")) (> (length kids) 2) (tca-use uses (tca-name (third kids))))
					(if (. helpers :find word)
						(each (# (if (eql (first %0) :keysym) (tca-use uses (tca-name %0)))) kids)))
				(each (# (push todo (list %0 uses))) kids))
			(:symbol (tca-use uses (tca-name node))))))

(defun tca-tree (file)
	; (tca-tree file) -> nodes
	;the nodes of a file, read under its lock, waited for as long as a busy
	;node may take to give it. One that is there and could not be read is
	;said, and not taken for a file with nothing in it: a Pi under the whole
	;suite was told the functions of a test module were none (2026-12-28)
	(defq nodes (list) had :nil)
	(with-read-lock (file (const (* 60 +second)))
		(when (defq in (file-stream file))
			(setq had :t nodes (first (tree-read in)) in :nil)))
	(unless (or had (= (age file) 0))
		(print file " (0) not read, what is said here is without it"))
	nodes)

(defun tca-read (file &optional nodes)
	; (tca-read file [nodes]) -> (defs top)
	;what a file defines, and what it uses as it is loaded, outside of any
	;of those. The forms are gone through in the order they are written, as
	;a native is all that comes after its (def-func), to its (def-func-end)
	(unless (defq known (. *tca_files* :find file))
		(defq defs (list) top (Fset 11) vp (ends-with ".vp" file) native :nil todo (list)
			exports (Fset 11) module :nil)
		(setq todo (rmap (# (list %0 :nil :nil)) (ifn nodes (tca-tree file))))
		(while (defq item (pop todo))
			;the definition the node is in, :nil at the top, and is it a form's head
			(bind '(node inside head) item)
			(defq in_def (or inside native) uses (if in_def (elem-get in_def +tca_def_uses) top))
			(case (elem-get node +tree_node_kind)
				(:form
					(task-slice)
					(defq kids (filter (# (not (find (elem-get %0 +tree_node_kind) '(:blank :comment)))) (elem-get node +tree_node_body))
						word (if (nempty? kids) (tca-name (first kids)))
						;one that is unquoted, ,n in a macro, is not known here
						n (length kids) name (and (> n 1) (not (starts-with "," (str (third (second kids)))))
							(tca-name (second kids)))
						kind (if word (. +tca_kinds :find word)) from 0 names :nil)
					(cond
						((and kind name)
							;a getter and a setter are named for a field
							(setq from 2 names (list (case word
										("defgetmethod" (cat ":get_" (rest name)))
										("defsetmethod" (cat ":set_" (rest name)))
										(:t name)))
								kind (if vp "emitter" kind)))
						((and (eql word "ffi") (> n 1) (defq path (tca-path (second kids) file)))
							;the name a native is given. With none, in a (defq) or a
							;(deffimethod), it is a use of the native
							(if (and (> n 2) (defq name (tca-name (third kids))) (not vp))
								(setq from n names (list name) kind "native" name path)
								(tca-use uses path)))
						((and vp (eql word "def-func") (> n 1))
							(if (defq path (tca-path (second kids) file))
								(setq from n names (list path) kind "native")))
						((and vp (eql word "def-method") (> n 2))
							;one that others stand in for, or that stands in for
							;another, is called by the name of the method too
							(when (defq found (tca-native name (tca-name (third kids))))
								(setq from n kind "native" names (list (first found)))
								(if (find (second found) '(:virtual :override :final))
									(push names (cat "virtual " (tca-name (third kids)))))))
						((and vp (eql word "def-func-end")) (setq native :nil))
						((and vp (find word +tca_calls) (> n 2))
							(when (defq method (tca-name (third kids)) found (tca-native name method))
								(tca-use uses (first found))
								(tca-use uses (cat "virtual " method))))
						((and vp (find word +tca_calls) (> n 1) (defq path (tca-path (second kids) file)))
							(tca-use uses path))
						((find word +tca_exports)
							(setq from n module :t)
							(tca-symbols (rest kids) exports))
						((and (find word '("." ".super" ".?")) (> n 2) (defq method (tca-name (third kids))))
							(tca-use uses method)))
					(when names
						(push defs (defq def (list names kind (elem-get node +tree_node_line) file (defq own (Fset 11)) +tca_how_none
							(and inside (eql (elem-get inside +tca_def_kind) "class")
								(first (elem-get inside +tca_def_names)))
							(not in_def))))
						(cond
							((and vp (eql kind "native")) (setq native def))
							((eql kind "native") (tca-use own name))
							((setq inside def)
								(if (eql kind "class") (tca-use own ":init")))))
					;a quoted list at the top calls nothing, a table of names say
					(each! (lambda (kid)
							(unless (and (nor inside native) (eql (elem-get kid +tree_node_kind) :form) (> (!) 0)
									(eql (third (elem-get kids (dec (!)))) "'"))
								(push todo (list kid inside (= (!) 0)))))
						(list kids) -1 from))
				(:symbol
					;what is used at the top is what is called there, a name in a
					;list or a map is not
					(if (or head (nql uses top)) (tca-use uses (tca-name node))))
				(:keysym
					(if head (tca-use uses (tca-name node))))
				(:string1
					;a file that is named, a child to be started say, has its main run
					(and (ends-with ".lisp\q" (elem-get node +tree_node_body)) (nql uses top)
						(tca-use uses (path-whole (trim (elem-get node +tree_node_body) "\q") file))))))
		;what is public, see the usage
		(defq program (and (not module) (ends-with ".lisp" file)
				(some (# (find "main" (elem-get %0 +tca_def_names))) defs)))
		(each (lambda (def)
				(defq name (or (elem-get def +tca_def_class) (first (elem-get def +tca_def_names))))
				(elem-set def +tca_def_public (cond
					(vp :t)
					(module (if (. exports :find name) :t))
					(program (if (eql name "main") :t))
					((or (elem-get def +tca_def_class) (elem-get def +tca_def_public)))))) defs)
		(. *tca_files* :insert file (setq known (list defs top))))
	known)

(defun tca-names (module)
	; (tca-names module) -> (tested used)
	;all that a test module names, in a check and not. What a function of
	;its own that a check calls names is in the check too. A child of
	;tests/ that it starts only uses what it names
	(defq tested (Fset 101) used (Fset 101) helpers (Fset 11) by_name (Fmap 11) todo (list) nodes (tca-tree module))
	(each (lambda (def)
			(defq name (first (elem-get def +tca_def_names)))
			(tca-use helpers name)
			(. by_name :insert name def)) (first (tca-read module nodes)))
	(tca-gather nodes tested used helpers)
	(. tested :each (# (push todo %0)))
	(while (defq name (pop todo))
		(when (defq def (. by_name :find name))
			(. by_name :erase name)
			(. (elem-get def +tca_def_uses) :each (# (unless (. tested :find %0) (tca-use tested %0) (push todo %0))))))
	;each file it names, a command it runs say, has its main run
	(each (lambda (file)
			(tca-use tested file)
			(when (and (starts-with "tests/" file) (ends-with ".lisp" file))
				(bind '(defs top) (tca-read file))
				(each (lambda (def) (. (elem-get def +tca_def_uses) :each (# (tca-use used %0)))) defs)
				(. top :each (# (tca-use used %0)))))
		(third (test-file-info module)))
	(list tested used))

(defun tca-bound ()
	; (tca-bound) -> defs
	;every name (ffi) gives a native, in the whole of the source: that of
	;class/num/ is given in class/lisp/root.inc
	(or *tca_bound*
		(setq *tca_bound* (reduce (lambda (out file)
					(if (nempty? (substr (ifn (load file) "") "(ffi "))
						(each (# (if (eql (elem-get %0 +tca_def_kind) "native") (push out %0)))
							(first (tca-read file))))
					out)
				(map (const tca-plain) (files-all-source '(".inc" ".lisp"))) (list)))))

(defun tca-how (modules files)
	; (tca-how modules files) -> defs
	;what the files define, each with how the modules test it. From the
	;names the modules use, to what those use, and so on
	(defq defs (list) by_name (Fmap 101) todo (list) tca-put (lambda (def)
			(each (lambda (name)
					(if (defq same (. by_name :find name)) (push same def)
						(. by_name :insert name (list def))))
				(elem-get def +tca_def_names)))
		tca-mark (lambda (name how)
			(each (lambda (def)
					(when (< (elem-get def +tca_def_how) how)
						(elem-set def +tca_def_how how)
						(push todo def)))
				(ifn (. by_name :find name) '()))))
	(defq reads (map (const tca-read) files))
	(each (lambda ((file_defs &ignore))
			(each (lambda (def)
					;how it is tested is of these modules only
					(push defs (setq def (cat def)))
					(elem-set def +tca_def_how +tca_how_none)
					(tca-put def)) file_defs)) reads)
	(if (some (# (ends-with ".vp" %0)) files)
		(each (# (unless (find (elem-get %0 +tca_def_file) files)
				(tca-put (elem-set (cat %0) +tca_def_how +tca_how_none)))) (tca-bound)))
	;the main of a file goes by the file's path as well
	(each (# (if (find "main" (elem-get %0 +tca_def_names))
			(. by_name :insert (elem-get %0 +tca_def_file) (list %0)))) defs)
	(each (lambda (module)
			(bind '(tested used) (tca-names module))
			(. tested :each (# (tca-mark %0 +tca_how_tested)))
			(. used :each (# (tca-mark %0 +tca_how_used)))) modules)
	(each (lambda ((& top)) (. top :each (# (tca-mark %0 +tca_how_reached)))) reads)
	(while (defq def (pop todo))
		(task-slice)
		;the native of a name that is tested is tested by it as much
		(defq how (if (and (eql (elem-get def +tca_def_kind) "native") (not (ends-with ".vp" (elem-get def +tca_def_file))))
			(elem-get def +tca_def_how) +tca_how_reached))
		(. (elem-get def +tca_def_uses) :each (# (tca-mark %0 how))))
	defs)

(defun tca-group (file modules)
	; (tca-group file modules) -> defs
	;the files its modules assure are looked at together, and once
	(defq key (str modules (if opt_t file "")))
	(or (. *tca_groups* :find key)
		(progn
			(defq files (list file))
			(unless opt_t
				(each (lambda (module)
						(each (# (unless (find %0 files) (push files %0))) (test-cover-of module)))
					modules))
			(. *tca_groups* :insert key (defq group (tca-how modules files)))
			group)))

(defun tca-said? (module)
	; (tca-said? module) -> :t | :nil
	;is a module the one word :t, that holds its file to nothing
	(eql (trim (ifn (load module) "") "\n") ":t"))

(defun work (file)
	(defq modules (if opt_t (list opt_t) (ifn (. *test_covers* :find file) '()))
		none (empty? modules)
		defs (filter (# (and (eql (elem-get %0 +tca_def_file) file) (nql (elem-get %0 +tca_def_kind) "emitter")))
			(if none (first (tca-read file)) (tca-group file modules)))
		public (filter (# (elem-get %0 +tca_def_public)) defs)
		counts (map (lambda (how) (length (filter (# (= (elem-get %0 +tca_def_how) how)) public)))
			(list +tca_how_tested +tca_how_used +tca_how_reached +tca_how_none)))
	(unless (or opt_s (and none (not opt_v)))
		(each (lambda ((names kind line & & how class shown))
				(if (or opt_v (/= how +tca_how_tested))
					(print file " (" line ") " (if shown "" "private ") kind " "
						(if class (cat class " ") "") (first names) ", " (elem-get +tca_how_text how))))
			(sort (cat (if opt_v defs public)) (# (- (elem-get %0 +tca_def_line) (elem-get %1 +tca_def_line))))))
	(cond
		(none (print file ": " (length public) " public, no test module"))
		((every (const tca-said?) modules)
			(print file ": " (length public) " public, taken as covered, its module is only :t"))
		((empty? public))
		((print file ": " (length public) " public, " (first counts) " tested, " (second counts) " only used, "
				(third counts) " only reached, " (last counts) " not tested"))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_v :nil opt_s :nil opt_t :nil opt_j 0 args (options stdio usage)))
		;only source files, and of tests/ only the suite itself, unless
		;the test module to go by is given
		(defq jobs (filter (# (or opt_t (not (starts-with "tests/" %0)) (eql %0 "tests/suite.inc")))
			(map (const tca-plain) (options-files args '(".vp" ".inc" ".lisp")))))
		(farm-files (cat (first args) (if opt_v " -v" "") (if opt_s " -s" "") (if opt_t (cat " -t " opt_t) ""))
			;those near each other are assured by the same modules, and a module
			;is read the once by a task, so they stay in their order, so many
			;at a time; one node does them all at once
			jobs (if (or (> opt_j 0) (= (length (lisp-nodes :t)) 1)) opt_j 48) (lambda (files)
				(when (nempty? files)
					(test-cache-load)
					(test-covers-read)
					(each (const work) files))))))
