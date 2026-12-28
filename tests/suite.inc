;;;;;;;;;;;;;;;;;;;;;
; unit test framework
;;;;;;;;;;;;;;;;;;;;;

; Run from the TUI with: tests
; Or host shell: echo "tests" | ./run_tui.sh -f
; See 'tests -h' for the options.

; A test module is any .lisp in the folders of tests/ that hold them,
; +test_roots, but for a data/ folder's. It is found automatically, and runs
; as top level code in an environment of its own, so nothing it defines is
; seen by the next module.

; The modules run in parallel, in batches of -j modules to a task, farmed
; out over the nodes. The default is one. A module can so make no use of
; what another leaves behind, and must name any file or service it makes
; so as not to clash. Tests that do depend on each other, as the lock
; service tests do through its history, must be in the one module.
; A -j larger than the number of modules runs them all in the one task.

; Three things decide what is run. A file is a dependency of what names it.
; A module assures the file it has the name of: tests/ is laid out as the
; tree is, and tests/lib/math/vector.lisp assures lib/math/vector, all
; there is of that name, .inc .vp .lisp and .shader. One that has the name
; of a folder, tests/class/num.lisp, assures the files in class/num/.
; More after a _ is a part of the same, tests/lib/math/vector_edges.lisp, so a file
; can have several modules. One that assures others too says so in a line,
; ;assures lib/crypto/hkdf class/fixed
; and to assure it is to hold it to all it is to do. And a file that a
; module assures is covered. A change to a file voids its cover, so what
; assures it is run, and once that has passed the file is covered again:
; nothing else that stands on it is run, as what is proven once is not
; proven again by all that relies on it. A file that no module assures has
; nothing to say it still holds, so a change to it runs all that stands on
; it, by way of any other file no module assures. A module can be the one
; word :t, its file is taken as covered with nothing to hold it to, or the
; one word :nil, which is as no module: the file is never covered. Under them all are the
; host programs, the core's native code and the Lisp every task starts
; with, those of them that are not covered. 'tests -u' lists what has no
; cover, what costs most first. How good the cover is, whether a module
; gets to every path and edge of its file, is not asked here: a module that
; misses something is a module to improve, not a reason to run others.
; What a module gave is kept, with the run it was in, and with each file
; the run its content was last seen to change in: a module is run if one of
; the files it stands on has changed since. 'tests -a' runs them all
; whatever is kept, which is what a release is tested with.

(import "lib/class/struct.inc")
(import "lib/files/files.inc")
(import "lib/task/pipe.inc")
(import "lib/task/cmd.inc")
(import "lib/crypto/sha256.inc")
(import "lib/text/searching.inc")

;what is known of a file: when it was changed, a hash of what is in it, the
;files it names, the run its content was last seen to change in, and, of a
;module, the files it says it assures
(enums +test_file 0
	(enum age hash names changed assures))
;what is kept of a module: the run it last passed in, or +test_failed or
;+test_not_run, what it counted, and how long it took, ms
;what holds a node up, (test-watched): the longest a task there was kept
;waiting, us, how many times it was over +test_hold_ms, how long the
;module ran, ms, the module, and the check it was on its way to, where it
;is and its name
(enums +test_hold 0
	(enum us times ran module where name))
(enums +test_kept 0
	(enum ran passes failures skips ms))

(defq *test_passes* 0 *test_failures* 0 *test_skips* 0
	*test_verbose* :nil *test_frames* :nil *test_module* ""
	;the folders of tests/ whose every .lisp is a module: those laid out as
	;the tree is, and those of the system as a whole
	+test_roots ''("apps" "class" "cmd" "gui" "lib" "service" "sys" "system" "solo" "release")
	;the last line a batch's task prints is its counts, and how long a
	;task may say nothing before a retry. Before it, a line for each
	;module. A batch whose node has gone is given again as soon as it has,
	;(Farm :refresh). This is for one that hangs on a node still there, and
	;is long: one check of a slow module is a quarter of an hour on an
	;emulated CPU with others beside it. At five minutes eleven were run two
	;and three times beside themselves, each slower for it, and after three
	;the farm stops and every batch still out has no result. A check, or a
	;(test-note), starts the time again
	;with -w each module is run alone, and a line for what it held its node
	;by: *test_checked* is when each check of it was made, where and its name
	+test_held_line "=w= " +test_hold_ms 100 *test_watch* :nil *test_checked* (list) *test_holds* (list)
	+test_counts "=== " +test_module_counts "=#= " +test_retry 3600000000
	;where the tests of the 3D demos and games are, (test-modules-here)
	+test_demos "tests/apps/demos/"
	;the line of a module that looks at every source file of the tree
	+test_whole_tree ";stands on the whole tree"
	;the start of a line of a module that looks through a folder as it
	;runs, then the folder and the ends of the names it looks at,
	;(test-files-of)
	+test_files_of ";stands on the files of "
	;the start of a line of a module that says what it assures besides what
	;it has the name of, then their names, (test-assured), and the ends of
	;the files a name is of
	+test_assures ";assures "
	+test_ends ''(".inc" ".vp" ".lisp" ".shader")
	;with -p a run says how it goes, a line each, for a progress bar or
	;whatever reads it as it comes: what is to run and why, what was kept,
	;each module as it starts and as it is done, and when it is over
	+test_progress "=p= " +test_fail "[FAIL] " *test_progress* :nil *test_t0* 0 *test_ran* 0 *test_to_run* 0
	;the batches, and how long each module took the last time it ran, ms,
	;and of each batch out, when it went, how long it took the last time
	;and when it is next said to be late
	*test_batches* :nil *test_last* (Fmap 31) *test_out* (Fmap 31)
	;what is kept of the modules, saved as a run goes, no more often than
	;this, us, so one that is stopped has kept what it found: when it was
	;last saved, and is there more to. A module that failed, and one that
	;was to run and has not yet, have these in place of the run they passed in
	*test_kept* :nil *test_saved* 0 *test_unsaved* :nil +test_save_every 10000000
	+test_failed -1 +test_not_run -2
	;what each module stood on when the run was planned, (test-as-planned?),
	;and what each file was as it was last looked at, (test-unproven)
	;what all stand on is there by this name
	*test_planned* (Fmap 31) *test_looked* (Fmap 101) +test_under_all ""
	;each check as it is made, mailed to the task that farmed its module,
	;-r: the module, which check it is of it, where and its name. That
	;task keeps the last of each module and says it, so a module that hangs
	;is seen at the check it last made. Where it is, file:line, is the
	;reader's as the assertion's macro is expanded, (repl-info): the file it
	;is in, the module or one it imports, and the line the top level form
	;it is in ends on, its own when it is at the top level
	*test_report* :nil *test_file* "" *test_seq* 0 *test_checks* :nil *test_at* (Fmap 31)
	;a batch is late past three times its time the last time and 10 seconds,
	;or 30 seconds if it has none, and is said to be so again each time it is
	;as late again. A full run has the machine busy, and a module takes some
	;times its time alone, not more
	+test_late_times 3 +test_late_ms 10000 +test_late_unknown 30000
	;which run this is, counted from the first that was kept, and the
	;modules that assure each file, (test-covers-read)
	*test_serial* 1 *test_covers* (Fmap 101)
	;what is known of each file, +test_file, the counts of each module
	;that was run, and the commands there are
	*test_files* (Fmap 101) *test_done* (Fmap 31) *test_cmds* :nil *test_child* :nil)

;;;;;;;;;;;
; reporting
;;;;;;;;;;;

(defun test-where ()
	; (test-where) -> str
	;where the reader is, file:line, for an assertion's macro to keep
	(bind '(file line) (repl-info))
	(cat file ":" (str line)))

(defun test-told (name where)
	;a check is made, said to the task that farmed the module if there is
	;one, with where it is, file:line, if it is known
	(++ *test_seq*)
	(if *test_watch* (push *test_checked* (list (pii-time) (ifn where "-") name)))
	(if *test_report* (mail-send *test_report*
			(cat *test_file* " " (str *test_seq*) " " (ifn where "-") " " name))))

(defun test-note (text)
	; (test-note text)
	;what a module waits on, said to the task that farmed it as a check is,
	;and not counted: a wait that does not end says what it waits for. It
	;has the number of the check before it, and takes that check's place
	(if *test_watch* (push *test_checked* (list (pii-time) "-" text)))
	(if *test_report* (mail-send *test_report* (cat *test_file* " " (str *test_seq*) " - " text)))
	(if *test_verbose* (print "[NOTE] " text)))

(defun test-pass (name &optional where)
	;a module gives way to the others of its node between one thing held
	;to and the next. One that works for a second with never a mail is a
	;second that every task on its node is late by, (test-watch)
	(task-slice)
	(++ *test_passes*)
	(test-told name where)
	(if *test_verbose* (print "[PASS] " name)))

(defun test-text? (v)
	; (test-text? v) -> :t | :nil
	;is a string text, no control byte in it but a tab or an end of line
	(notany (# (and (< (defq c (code %0)) 32) (not (find c '(9 10 13))))) v))

(defun test-shown (v other)
	; (test-shown v other) -> v | str
	;a value as a failure prints it. A string that is not text, bytes, a
	;buffer of floats say, is its length, where it first differs from the
	;other, and 16 bytes from there in hex: as it is, it is NULs and worse
	(cond
		((or (not (str? v)) (test-text? v)) v)
		(:t (defq i 0 n (if (str? other) (min (length v) (length other)) 0))
			(while (and (< i n) (eql (elem-get v i) (elem-get other i))) (++ i))
			(cat "<" (str (length v)) " bytes, from " (str i) ": "
				(hex-encode (slice v i (min (length v) (+ i 16)))) ">"))))

(defun test-fail (name expected got &optional where)
	(++ *test_failures*)
	(test-told name where)
	(print +test_fail *test_module* ": " name " | Expected: " (test-shown expected got)
		" | Got: " (test-shown got expected)))

(defun test-skip (name why &optional where)
	; (test-skip name why [where])
	;a test that can't run here, shown in verbose mode, counted in the summary
	(++ *test_skips*)
	(test-told name where)
	(if *test_verbose* (print "[SKIP] " name ", " why)))

(defun report-header (section_name)
	(when *test_verbose*
		(print)
		(print "=== Testing: " section_name " ===")))

(defun test-equal? (a b)
	; (test-equal? a b) -> :t | :nil
	;lists compare by content, to any depth, all else by eql. A list also
	;matches a nums or other vector with the same elements, as an expected
	;value can only be written as a list when it is nested. The pairs
	;still to compare are a list, this does not call itself
	(defq pairs (list a b) same :t)
	(while (and same (nempty? pairs))
		(defq b (pop pairs) a (pop pairs))
		(cond
			((and (array? a) (array? b) (or (list? a) (list? b)))
				(if (= (length a) (length b))
					(each (# (push pairs %0 %1)) a b)
					(setq same :nil)))
			((eql a b))
			((setq same :nil))))
	same)

(defun equal? (a b)
	; (equal? a b) -> :t | :nil
	;loose equality, do they print the same
	(eql (str a) (str b)))

(defun test-output (code)
	; (test-output code) -> str
	;what a snippet of Lisp code prints, run in a task of its own so that
	;nothing reaches the terminal. The code is a command line, so use {}
	;for its strings, and it can not hold a | or a !, they split a pipe.
	(defq out (list))
	(pipe-run (cat "lisp -r " code) (# (push out %0)))
	(join out ""))

(defun test-check (name expected got &optional where)
	(if (test-equal? expected got)
		(test-pass name where)
		(test-fail name expected got where)))

;;;;;;;;;;;;
; assertions
;;;;;;;;;;;;

(defmacro assert-eq (name expected form)
	; (assert-eq name expected form)
	;the form must give a result that is eql to expected
	(defq res (gensym) exp (gensym) where (test-where))
	`(progn
		(defq ,res ,form ,exp ,expected)
		(if (eql ,exp ,res)
			(test-pass ,name ,where)
			(test-fail ,name ,exp ,res ,where))))

(defmacro assert-true (name form)
	; (assert-true name form)
	`(assert-eq ,name :t (if ,form :t :nil)))

(defmacro assert-list-eq (name expected form)
	; (assert-list-eq name expected form)
	;the form must print the same as expected, so a list matches a nums
	(defq res (gensym) exp (gensym) where (test-where))
	`(progn
		(defq ,res ,form ,exp ,expected)
		(if (eql (str ,exp) (str ,res))
			(test-pass ,name ,where)
			(test-fail ,name ,exp ,res ,where))))

(defmacro assert-error (name form expected)
	; (assert-error name form expected)
	;the form must throw the error expected, a part of the error's text: the
	;words a throw gave, or a native's, {(elem-get seq idx) not_valid_index}.
	;Any other error is not caught, the module stops with it and it is seen:
	;an error expected never surfaces, and one not expected never passes
	(defq where (test-where))
	`(if (catch (progn ,form :nil) (found? (str %0) ,expected))
		(test-pass ,name ,where)
		(test-fail ,name ,expected "no error" ,where)))

(defmacro test-cases (&rest cases)
	; (test-cases form expected form expected ...)
	;a table of forms and the result each must give, lists compared by
	;content. Each case is named by the text of its form.
	(defq where (test-where))
	(cat '(progn) (map (lambda ((form expected))
				(list 'test-check (str form) expected form where)) (partition cases 2))))

;;;;;;;;;;;;;;;;;;;;;;
; the cache of results
;;;;;;;;;;;;;;;;;;;;;;

(defun test-cache-path ()
	;the cache is with the objects of the CPU and ABI that is running, so
	;each machine, and the emulator, has its own
	(cat (load-path) "tests/cache"))

(defun test-hex (byte_data)
	;the first 16 bytes, as hex
	(apply (const cat) (map! (# (byte-to-hex-str (code %0))) (list byte_data) 0 16)))

(defun test-vp-of (folder)
	; (test-vp-of folder) -> paths
	;the .vp files of a folder, not of those in it
	(defq out (list))
	(and (nempty? folder) (/= (age folder) 0)
		(each! (lambda (name type)
				(and (eql type "f") (ends-with ".vp" name) (push out (cat folder "/" name))))
			(unzip (split (pii-dirlist folder) ",") 2)))
	out)

(defun test-def-func? (line fname)
	; (test-def-func? line fname) -> :t | :nil
	;is this the line a native function of that name starts on
	(and (starts-with "(def-func " line) (ends-with (cat "/" fname "\q" "))") line)))

(defun test-natives (file line)
	; (test-natives file line) -> paths
	;the native code a line with an ffi on it calls, each function named
	;as file#name: the .vp file of the file's own folder, or of the folder a
	;path on the line is in, that makes a function of the name the path
	;ends with. Native code that is not the core's, a library's or an
	;app's, is in the boot image, but only what calls a function of it
	;stands on it, and on that function, not the rest of its file. An app
	;names its own as (cat *app_root* "name"), a name with no path, of the
	;file's own folder
	(defq out (list) app (found? line "*app_root*")
		own (slice file 0 (max 0 (dec (ifn (rfind "/" file) 1)))))
	(each (lambda (piece)
			(each (lambda (word)
					(defq fname :nil folder :nil)
					(cond
						((and (find "/" word) (= (age word) 0))
							;(rfind) gives the place after the slash
							(defq at (ifn (rfind "/" word) 1))
							(setq fname (slice word at -1)
								folder (if (starts-with "./" word) own (slice word 0 (dec at)))))
						((and app (nempty? word) (not (find "/" word)))
							(setq fname word folder own)))
					(when fname
						(each (lambda (vp)
								(and (some (# (test-def-func? %0 fname)) (split (ifn (load vp) "") "\n"))
									(not (find (defq name (cat vp "#" fname)) out))
									(push out name)))
							(test-vp-of folder))))
				(split piece " ()")))
		(split line "\q{}"))
	out)

(defun test-native-text (vp fname)
	; (test-native-text vp fname) -> str
	;what a native function is made of: its file's head, the includes and
	;what is set up before the first function, and its own block
	(defq head (list) block (list) in :nil started :nil)
	(each (lambda (line)
			(cond
				(in (push block line) (if (starts-with "(def-func-end)" line) (setq in :nil)))
				((starts-with "(def-func " line)
					(setq started :t)
					(when (test-def-func? line fname) (setq in :t) (push block line)))
				((not started) (push head line))))
		(split (ifn (load vp) "") "\n"))
	(join (cat head block) "\n"))

(defun test-cmd-line? (line)
	; (test-cmd-line? line) -> :t | :nil
	;does this line run a command line: a string on it may start with a
	;command, and all the command imports is stood on
	(some (# (found? line %0)) '("(pipe-run " "(pipe-farm " "(rack-run " "(Pipe ")))

(defun test-module? (path)
	; (test-module? path) -> :t | :nil
	;a module of the suite, any .lisp in a folder of +test_roots, or in one
	;in it, but for what is in a data/ folder, a child a module starts say.
	;No module stands on one: one that names another is not run again for
	;it. Not the suite's own files, nor what tests/net/ and tests/storage/
	;hold, which modules or a hand start
	(defq parts (split path "/"))
	(and (ends-with ".lisp" path) (> (length parts) 2) (eql (first parts) "tests")
		(find (second parts) +test_roots) (not (find "data" parts)) :t))

(defun test-file-scan (file text)
	; (test-file-scan file text) -> paths
	;the files a Lisp file names. What it imports or includes. Any word
	;of a line with a string on it that is the path of a file: a file, not
	;a folder, nothing of .git/, and not a test module, which no module
	;stands on, (test-module?). The native code of a line with an ffi on
	;it. And the command a string starts with, or has after a |, on a line
	;that runs a command line, (test-cmd-line?): a check named "key one" is
	;prose, and named the key command and all it imports. A file that runs
	;a command line it holds in a name, a helper's, has no string on that
	;line: every line of it is taken as running one. It can still name too
	;much, which costs a run that was not needed, and that is the safe way
	;to be wrong.
	(unless *test_cmds*
		(setq *test_cmds* (map (# (slice %0 4 -6)) (files-all "cmd" '(".lisp")))))
	(defq names (list) lines (split text "\n")
		cmd_all (some (# (and (test-cmd-line? %0) (not (find "\q" %0)) (not (find "{" %0)))) lines))
	(each (lambda (line)
			(if (find "ffi" (split line " ()"))
				(each (# (unless (find %0 names) (push names %0))) (test-natives file line)))
			(when (or (find "\q" line) (find "{" line))
				(defq pieces (split line "\q{}") cmd_line (or cmd_all (test-cmd-line? line)))
				(each (lambda (piece)
						(cond
							((and (> (!) 0)
									(or (ends-with "(import " (defq before (elem-get pieces (dec (!)))))
										(ends-with "(include " before)))
								(defq name (catch (path-to-absolute piece file) :nil))
								(and name (/= (age name) 0) (not (find name names)) (push names name)))
							(:t (each (lambda (part)
										(when (nempty? (defq words (split part " ")))
											(and cmd_line (find (first words) *test_cmds*)
												(not (find (defq name (cat "cmd/" (first words) ".lisp")) names))
												(push names name))
											(each (lambda (word)
													(and (find "/" word) (not (find word names)) (nql word file)
														(not (starts-with ".git/" word)) (not (test-module? word))
														(defq stat (pii-fstat word)) (not (folder-mode? (elem-get stat +fstat_mode)))
														(push names word))) words)))
									(split piece "|")))))
					pieces)))
		lines)
	names)

;a file that is named and is longer than this is not read
(defq +test_file_most 16777216
	;the rules of what a file names, (test-file-scan): when they change,
	;what a cache made by others says a file names is not kept
	+test_scan_version "7")

(defun test-assured (text)
	; (test-assured text) -> names
	;what a module says it assures besides what it has the name of, any
	;number of names to a line that starts +test_assures, any number of
	;lines. A module that is the one word :nil assures nothing, and that is
	;what is given back
	(reduce (lambda (out line)
			(cond
				((eql line ":nil") (push out line))
				((starts-with +test_assures line)
					(each (# (if (nempty? %0) (push out %0)))
						(split (slice line (length +test_assures) -1) " "))))
			out)
		(split text "\n") (list)))

(defun test-named (name)
	; (test-named name) -> paths
	;the source files a name is of: lib/math/vector is of vector.inc and
	;any other of +test_ends there is, and if there is none, the name of a
	;folder is of the files in it, not of those in a folder of it
	(defq out (filter (# (/= (age %0) 0)) (map (# (cat name %0)) +test_ends)))
	(and (empty? out) (defq stat (pii-fstat name)) (folder-mode? (elem-get stat +fstat_mode))
		(each! (lambda (file type)
				(and (eql type "f") (some (# (ends-with %0 file)) +test_ends) (push out (cat name "/" file))))
			(unzip (split (pii-dirlist name) ",") 2)))
	out)

(defun test-name-of (module)
	; (test-name-of module) -> paths
	;the source files a module has the name of. What is after the last _ is
	;left off till there are some: service/source/app_impl is of app_impl if there is
	;one, and not a part of app
	(defq at (rfind "/" module) folder (slice module (const (length "tests/")) at) files (list)
		name (slice module at (const (dec (neg (length ".lisp"))))))
	(while (and name (empty? (setq files (test-named (cat folder name)))))
		(setq name (if (defq cut (rfind "_" name)) (slice name 0 (dec cut)))))
	files)

(defun test-includes (file text)
	; (test-includes file text) -> paths
	;the files a VP file includes, those that are there
	(defq out (list))
	(each (lambda (line)
			(when (find "\q" line)
				(defq pieces (split line "\q"))
				(each! (lambda (piece)
						(when (ends-with "(include " (elem-get pieces (dec (!))))
							(defq name (catch (path-to-absolute piece file) :nil))
							(and name (/= (age name) 0) (not (find name out)) (push out name))))
					(list pieces) 1)))
		(split text "\n"))
	out)

(defun test-file-info (file)
	; (test-file-info file) -> +test_file record
	;what is known of a file. It is read only if its time is not what it
	;was when it was last looked at, and has changed only if what is in it
	;is not the same
	;a native function, file#name, is its file's age and its own block
	(defq hash_at (find "#" file) double (if hash_at (slice file 0 hash_at) file)
		info (. *test_files* :find file) now (age double))
	(unless (and info (= (first info) now))
		;not all of a file that is very big, a film, a store: it is taken as
		;its time and its length. A test that named this machine's store, 4GB
		;of it, asked for that much memory and the run stopped
		(defq stat (pii-fstat double) size (if stat (elem-get stat +fstat_fsize) 0)
			text (cond
				(hash_at (test-native-text double (slice file (inc hash_at) -1)))
				((> size +test_file_most) (cat (str now) " " (str size)))
				((ifn (load file) "")))
			text_hash (test-hex (sha256 text)))
		(. *test_files* :insert file (setq info (list now text_hash
					;a native stands on what its file includes too, the macros
					;that make its code may be in a .inc beside it
					(cond
						((or hash_at (ends-with ".lisp" file) (ends-with ".inc" file)) (test-file-scan file text))
						((ends-with ".vp" file) (test-includes file text))
						((list)))
					(if (and info (eql text_hash (second info))) (elem-get info +test_file_changed) *test_serial*)
					(if (test-module? file) (test-assured text) (list))))))
	info)

(defun test-cover-of (module)
	; (test-cover-of module) -> paths
	;every source file a module assures: what it has the name of, and what
	;it says besides
	(defq says (elem-get (test-file-info module) +test_file_assures))
	(if (find ":nil" says) (list)
		(reduce (lambda (out name) (each (# (unless (find %0 out) (push out %0))) (test-named name)) out)
			says (test-name-of module))))

(defun test-modules (&optional pattern)
	; (test-modules [pattern]) -> paths
	;all the suite modules, sorted, those with pattern in the path if given
	(sort (filter (# (and (test-module? %0) (or (not pattern) (found? %0 pattern))))
			(files-all "tests" '(".lisp")))))

(defun test-small? ()
	; (test-small?) -> :t | :nil
	;is this a node whose CPU is emulated
	(starts-with "obj/vp64" (load-path)))

(defun test-modules-here (&optional small)
	; (test-modules-here [small]) -> paths
	;all the suite modules this machine is for. The demos and games of 3D
	;are for one with a GPU and a CPU to go with it, never an emulated CPU
	;or one like a Raspberry Pi 4, small: theirs are left out there. Any is
	;run anywhere by its name
	(if (or small (test-small?))
		(filter (# (not (starts-with +test_demos %0))) (test-modules))
		(test-modules)))

(defun test-covers-read ()
	; (test-covers-read) -> ((module file) ...)
	;which modules assure each file, of every module of the suite, not only
	;those that are to be run. One of tests/release/ assures nothing, it is
	;run for a release and at no other time. Gives back what is said to be
	;assured and is of no file
	(setq *test_covers* (Fmap 101))
	(defq gone (list))
	(each (lambda (module)
			(each (lambda (file)
					(if (defq mods (. *test_covers* :find file)) (push mods module)
						(. *test_covers* :insert file (list module))))
				(test-cover-of module))
			(each (# (and (nql %0 ":nil") (empty? (test-named %0)) (push gone (list module %0))))
				(elem-get (test-file-info module) +test_file_assures)))
		(filter (# (not (starts-with "tests/release/" %0))) (test-modules)))
	gone)

(defun test-covered? (file &optional module)
	; (test-covered? file [module]) -> :t | :nil
	;does a module other than this one assure the file. Then this one does
	;not stand on it, nor on what is under it. A native, file#name, is
	;covered by itself or with all of its file. What this one assures it
	;does stand on, whatever others assure it too
	(defq mods (or (. *test_covers* :find file)
			(if (defq hash_at (find "#" file)) (. *test_covers* :find (slice file 0 hash_at)))))
	(and mods (not (find module mods)) :t))

(defun test-stands-on (files &optional module)
	; (test-stands-on files [module]) -> files
	;the files, and every file they name, and those name, but none that
	;another module assures, nor any by way of one
	(defq at 0)
	(while (< at (length files))
		(each (# (unless (or (find %0 files) (test-covered? %0 module)) (push files %0)))
			(third (test-file-info (elem-get files at))))
		(setq at (inc at)))
	(sort files))

(defun test-latest (files)
	; (test-latest files) -> (serial file)
	;the run the latest change to any of these files was seen in, and which
	;of them that is
	(reduce (lambda (best file)
			(if (> (defq changed (elem-get (test-file-info file) +test_file_changed)) (first best))
				(list changed file) best))
		files (list 0 "")))

(defun test-core ()
	; (test-core) -> paths
	;the native code under everything, the core's: the .vp of sys/, class/,
	;gui/ and service/ and all they include, and what builds it, the
	;assembler, the translators and what makes the boot image. The native
	;code of a library or an app is not here: only what calls it stands on
	;it, (test-natives)
	;only what they include, as the native code is built: a service names
	;the Lisp of a library, and that is its Lisp's to stand on, not the core
	(defq files (cat
			(filter (# (some (lambda (top) (starts-with top %0)) '("sys/" "class/" "gui/" "service/")))
				(map (# (if (starts-with "./" %0) (slice %0 2 -1) %0)) (files-all "." '(".vp"))))
			(map (# (if (starts-with "./" %0) (slice %0 2 -1) %0))
				(cat (files-all "lib/asm" '(".inc" ".lisp")) (files-all "lib/trans" '(".inc" ".lisp")))))
		at 0)
	(setq files (filter (# (not (test-covered? %0))) files))
	(while (< at (length files))
		(defq file (elem-get files at))
		(each (# (unless (or (find %0 files) (test-covered? %0)) (push files %0)))
			(test-includes file (ifn (load file) "")))
		(setq at (inc at)))
	(sort files))

(defun test-base ()
	; (test-base) -> paths
	;what every module stands on, those files of it no module assures: the
	;core's native code by its source, the host programs, the Lisp every
	;task starts with, and the suite itself with all that it imports, which
	;a module can call. Not the boot image as a whole: a library's native
	;code is in it too, and a change to that is a change to what calls it,
	;not to everything
	(reduce (# (if (find %1 %0) %0 (push %0 %1)))
		(cat (sort (files-all (slice (load-path) 0 -2) '("chrysalisp" "chrysalisp.exe")))
			(test-stands-on (filter (# (not (test-covered? %0)))
				'("class/lisp/root.inc" "tests/suite.inc" "cmd/tests.lisp"))))
		(test-core)))

(defun test-tree-files ()
	; (test-tree-files) -> paths
	;every source file of the tree and every doc, not what tests leave in
	;tests/scratch, nor the docs of deps/, other projects', nor of usr/, a
	;user's own, a chat's log among them
	(filter (# (nor (starts-with "tests/scratch/" %0) (starts-with "deps/" %0)
			(and (starts-with "usr/" %0) (ends-with ".md" %0))))
		(map (# (if (starts-with "./" %0) (slice %0 2 -1) %0))
			(files-all "." '(".vp" ".inc" ".lisp" ".shader" ".md")))))

(defun test-files-of (text)
	; (test-files-of text) -> paths
	;the files a module finds as it runs, by a line of its own for each
	;folder it looks through, +test_files_of, the folder and the ends of
	;the names it looks at: what it finds is named nowhere, so no scan
	;could see it. Not what tests leave in tests/scratch
	(defq out (list))
	(each (lambda (line)
			(when (starts-with +test_files_of line)
				(defq words (filter nempty? (split (slice line (length +test_files_of) -1) " ")))
				(each (# (unless (or (starts-with "tests/scratch/" %0) (find %0 out)) (push out %0)))
					(map (# (if (starts-with "./" %0) (slice %0 2 -1) %0)) (files-all (first words) (rest words))))))
		(split text "\n"))
	(sort out))

(defun test-module-files (module)
	; (test-module-files module) -> paths
	;all a module stands on: what it assures, what it names that no other
	;module does, (test-stands-on); every source file if it looks at them
	;all, said in a line of its own, +test_whole_tree; and the files of the
	;folders it looks through, (test-files-of)
	(defq text (ifn (load module) "")
		files (test-stands-on (cat (list module) (test-cover-of module)) module))
	(if (found? text +test_whole_tree) (setq files (cat files (test-tree-files))))
	(cat files (test-files-of text)))

(defun test-paths-text (files)
	; (test-paths-text files) -> str
	;a list of paths as the cache keeps it, a - for none, never nothing
	;between two tabs
	(if (empty? files) "-" (join files " ")))

(defun test-paths (text)
	; (test-paths text) -> paths
	;and as it was, (test-paths-text)
	(if (eql text "-") (list) (split text " ")))

(defun test-cache-load ()
	; (test-cache-load) -> fmap
	;what was kept, of the files to *test_files*, and of the modules as a
	;map of +test_kept records. This run is the one after the last kept.
	;What was kept by other rules says only how long a module took
	(defq kept (Fmap 31) tab "\t" serial 0
		lines (split (ifn (load (test-cache-path)) "") "\n")
		same (some (# (if (starts-with (cat "V" tab) %0) (eql (slice %0 2 -1) +test_scan_version))) lines))
	(each (lambda (line)
			(defq fields (split line tab) kind (first fields))
			(cond
				((and same (eql kind "S")) (setq serial (str-to-num (second fields))))
				((and same (eql kind "F"))
					(bind '(& file mtime text_hash changed names assures) fields)
					(. *test_files* :insert file (list (str-to-num mtime) text_hash
							(test-paths names) (str-to-num changed) (test-paths assures))))
				((and (eql kind "M") (<= 6 (length fields) 7))
					;the counts and the time, into the one list
					(. kept :insert (second fields)
						(map! (const str-to-num) (list fields) 3 -1
							(list (if same (str-to-num (third fields)) 0)))))))
		lines)
	(setq *test_serial* (inc serial))
	kept)

(defun test-save (text path)
	; (test-save text path)
	;all of it or none: a run may be stopped as it writes, and a file
	;written over is then the start of the one and the end of the other
	(defq new_path (cat path ".new"))
	(save text new_path)
	(unless (pii-rename new_path path)
		(pii-remove path)
		(save text path)
		(pii-remove new_path)))

(defun test-cache-save (kept)
	; (test-cache-save kept)
	(defq tab "\t" lines (list (cat "V" tab +test_scan_version) (cat "S" tab (str *test_serial*))))
	;a file or a module that is gone is not kept
	(. *test_files* :each (lambda (file (mtime text_hash names changed assures))
			(if (/= mtime 0)
				(push lines (join (list "F" file (str mtime) text_hash (str changed)
					(test-paths-text names) (test-paths-text assures)) tab)))))
	(. kept :each (lambda (module entry)
			(if (/= (age module) 0)
				(push lines (cat "M" tab module tab (join (map (const str) entry) tab))))))
	(test-save (join (sort lines) "\n") (test-cache-path)))

(defun test-as-planned? (module)
	; (test-as-planned? module) -> :t | :nil
	;is every file it stands on as it was when the run was planned, by its
	;time. If not it may have run on what is there no more: a trial edit
	;put back would have the file as it was, and the module passed on it
	(every (lambda (file)
			(or (not (defq was (. *test_files* :find file)))
				(= (first was) (age (slice file 0 (ifn (find "#" file) -1))))))
		(cat (ifn (. *test_planned* :find module) (list)) (ifn (. *test_planned* :find +test_under_all) (list)))))

(defun test-keep (modules)
	; (test-keep modules)
	;what each of these counted, if it has run to its end, is kept as of
	;this run
	(each (lambda (module)
			(when (defq counts (. *test_done* :find module))
				(. *test_kept* :insert module (cat (list (cond
						((/= (second counts) 0) +test_failed)
						((test-as-planned? module) *test_serial*)
						(+test_not_run))) counts))
				(setq *test_unsaved* :t)))
		modules))

(defun test-keep-begin (kept modules)
	; (test-keep-begin kept modules)
	;these are to run, and none has: a run that is stopped is to leave none
	;of them as it was before, passed, but only the time it took
	(setq *test_kept* kept *test_unsaved* :t *test_saved* 0)
	(each (# (if (defq was (. kept :find %0)) (elem-set was +test_kept_ran +test_not_run))) modules))

(defun test-keep-save (&optional now)
	; (test-keep-save [now])
	;what is kept is saved if there is more of it, and it is time to, or now
	(when (and *test_kept* *test_unsaved* (or now (> (- (pii-time) *test_saved*) +test_save_every)))
		(test-cache-save *test_kept*)
		(setq *test_unsaved* :nil *test_saved* (pii-time))))

;a module that holds each file of many to the one thing, that check finds
;nothing in it say, proves it of a file at a time: a file it has proved
;that has not changed since is not looked at again. A proof is of what is in
;the file and in what proves it, not of their times: so it holds on any
;machine, and one made on one can be given to another, by its file

(defun test-proofs-path (module)
	; (test-proofs-path module) -> path
	;where what a module has proved is kept, beside the cache
	(cat (load-path) "tests/" (join (split module "/") "_") ".proofs"))

(defun test-proof (file)
	; (test-proof file) -> str
	;a file as it is now, the hash of what is in it, and its name
	(task-slice)
	(cat (test-hex (sha256 (ifn (load file) ""))) " " file))

(defun test-unproven (files by)
	; (test-unproven files by) -> files
	;those of the files the module that runs has not proved as they are
	;now, by the file by as it is now, what proves them: all, if that has
	;changed
	(defq proved (Fset 101) lines (split (ifn (load (test-proofs-path *test_file*)) "") "\n"))
	(and (nempty? lines) (eql (first lines) (test-proof by))
		(each! (lambda (line) (. proved :insert line)) (list lines) 1))
	;what is proved after is what was looked at here, not what is there by
	;then, (test-proven)
	(each (# (. *test_looked* :insert %0 (test-proof %0))) (cat (list by) files))
	(filter (# (not (. proved :find (. *test_looked* :find %0)))) files))

(defun test-proven (files by)
	; (test-proven files by)
	;these, and no others, are proved, as they were when (test-unproven)
	;looked at them: one edited since is not
	(test-save (join (map (# (ifn (. *test_looked* :find %0) (test-proof %0))) (cat (list by) files)) "\n")
		(test-proofs-path *test_file*)))

(defun test-uncovered (modules kept)
	; (test-uncovered modules kept) -> ((ms modules file) ...)
	;each file no module assures, how many modules a change to it runs and
	;how long those took the last time, the longest first
	(defq counts (Fmap 101) out (list) base (filter (# (not (test-module? %0))) (test-base))
		note-file (lambda (file ms)
			(ifn (defq was (. counts :find file)) (. counts :insert file (list ms 1))
				(elem-set was 0 (+ ms (first was)))
				(elem-set was 1 (inc (second was))))))
	(each (lambda (module)
			(task-slice)
			(defq was (. kept :find module) ms (if (and was (> (length was) +test_kept_ms)) (elem-get was +test_kept_ms) 0)
				files (cat base))
			(each (# (unless (or (starts-with "tests/" %0) (find %0 files)) (push files %0)))
				(test-stands-on (list module) module))
			(each (# (unless (. *test_covers* :find %0) (note-file %0 ms))) files))
		modules)
	(. counts :each (lambda (file (ms n)) (push out (list ms n file))))
	(sort out (# (- (first %1) (first %0)))))

;;;;;;;;
; runner
;;;;;;;;

;with leaks, a module that leaves more than this held on its node, once
;what a task's end lets go of is let go of, fails, (test-leak-run)
(defq +test_leak_kb 256)

(defun test-watch (nodes)
	; (test-watch nodes) -> (stop back)
	;a task on each of these nodes that sleeps a hundredth of a second
	;and notes how late it wakes, the latest, when that began, and how many
	;times it was over +test_hold_ms, till it is told to stop. A task gives
	;way to the others of its node only when it says so, and one that
	;does not for a second or two is why a test with a deadline fails
	;now and then, on a small machine, with nothing wrong in it
	(defq back (mail-mbox) said (mail-mbox))
	(list (map (lambda (node)
				(open-task (str `(progn (defq back (hex-decode ,(hex-encode back)) worst 0 at 0 times 0 going :t)
							(while going
								(defq t1 (pii-time))
								(task-sleep 10000)
								(defq late (- (pii-time) t1 10000))
								(if (> late ,(* +test_hold_ms 1000)) (++ times))
								(if (> late worst) (setq worst late at (+ t1 10000)))
								(if (mail-poll (list (task-mbox))) (setq going :nil)))
							(mail-send back (cat (str worst) " " (str at) " " (str times)))))
					node +kn_call_pin 0 said)
				(getf (mail-read said) +kn_msg_reply_id))
			nodes) back))

(defun test-watched (watch)
	; (test-watched watch) -> (us at times)
	;the watchers are stopped: the longest one of them was kept waiting,
	;when that began, and how many times that one was kept long
	(bind '(stop back) watch)
	(each (# (mail-send %0 "stop")) stop)
	(reduce (lambda (worst &ignore)
			(defq said (map (const str-to-num) (split (ifn (mail-read-timeout back (const (* 5 +second))) "0 0 0") " ")))
			(if (> (first said) (first worst)) said worst)) stop (list 0 0 0)))

(defun test-on-way (at checked)
	; (test-on-way at checked) -> (where name)
	;the check a module was on its way to at that time, the first it made
	;after, of ((time where name) ...): what held the node is what that
	;check is of, or what is between it and the one before
	(ifn (some (lambda ((made where name)) (if (>= made at) (list where name))) checked)
		(list "-" "its end")))

(defun test-holds-say (holds)
	; (test-holds-say holds)
	;what each module held its node by, the longest first, those that are
	;long enough to say
	(print "=== Held, the longest first ===")
	(print "  ms held   times    ms run  module, and the check it was on its way to")
	(each (lambda (hold)
			(print (pad (str (/ (elem-get hold +test_hold_us) 1000)) 9) (pad (str (elem-get hold +test_hold_times)) 8)
				(pad (str (elem-get hold +test_hold_ran)) 10) "  " (slice (elem-get hold +test_hold_module) 6 -6)
				", " (elem-get hold +test_hold_where) " " (elem-get hold +test_hold_name)))
		(filter (# (> (elem-get %0 +test_hold_us) (* +test_hold_ms 1000)))
			(sort holds (# (- (elem-get %1 +test_hold_us) (elem-get %0 +test_hold_us)))))))

(defun test-run-module (file)
	(setq *test_file* file *test_seq* 0)
	(defq *test_module* (slice file 6 -6))
	(env-push)
	;with frames on, functions the module defines or imports record their
	;calls, so an error says what was running, at some cost in speed
	(if *test_frames* (import "lib/debug/frames.inc"))
	(catch (import file)
		(progn (test-fail "module" "to run to the end" %0) :t))
	(env-pop))

(defun test-collect (cmd out)
	; (test-collect cmd out)
	;print what a batch of modules printed, and add its counts to ours. No
	;counts line means the task did not get to the end of the batch.
	(defq lines (split (ifn out "") "\n")
		counts (if (nempty? lines) (last lines) ""))
	(cond
		((starts-with +test_counts counts)
			(each! (# (cond
						((starts-with +test_module_counts %0)
							(defq fields (split (slice %0 (length +test_module_counts) -1) " "))
							(. *test_done* :insert (first fields) (map! (const str-to-num) (list fields) 1)))
						((starts-with +test_held_line %0)
							(defq fields (split (slice %0 (length +test_held_line) -1) " "))
							(push *test_holds* (cat (map! (const str-to-num) (list fields) 0 +test_hold_module)
									(slice fields +test_hold_module +test_hold_name) (list (join (slice fields +test_hold_name -1) " ")))))
						((print %0)))) (list lines) 0 -2)
			(bind '(passes failures skips) (map (const str-to-num)
					(split (slice counts (length +test_counts) -1) " ")))
			(setq *test_passes* (+ *test_passes* passes)
				*test_failures* (+ *test_failures* failures)
				*test_skips* (+ *test_skips* skips)))
		(:t (each (const print) lines)
			(setq *test_module* cmd)
			(test-fail "batch" "to run to the end" "no result"))))

(defun test-held ()
	; (test-held) -> kb
	;what this node holds, once what a task's end lets go of is let go of:
	;the cells in use, not the total less what is free, which moves as a
	;heap takes a block or gives one back
	(/ (elem-get (kernel-stats :t) +kernel_stat_mem_inuse) 1024))

(defun test-leak-run (module)
	;a module run alone, in a task of its own on this node, twice: what it
	;says the first time is counted, and what this node holds before the
	;second and after its task has gone is compared. More held then is a
	;leak, what grows each time it is run; what is made once and kept, the
	;glyphs of a font, is not. Chris: "After each test module we should
	;compare the memory use before and after"
	(defq out (list) cmd (cat "echo ! tests -c " module))
	(pipe-run cmd (# (push out %0)))
	(test-collect cmd (join out ""))
	(defq held (test-held))
	(pipe-run cmd (# %0))
	(defq more (- (test-held) held))
	(when (> more +test_leak_kb)
		(setq *test_module* (slice module 6 -6))
		(test-fail "memory" (cat "no more than " (str +test_leak_kb) "kb held after it") (cat (str more) "kb more held"))
		(if (defq counts (. *test_done* :find module)) (elem-set counts 1 (inc (second counts)))))
	(when *test_kept*
		(test-keep (list module))
		(test-keep-save)))

;;;;;;;;;;
; progress
;;;;;;;;;;

(defun test-say (&rest fields)
	; (test-say field ...)
	;a line of how the run goes, with -p, sent on at once: what reads it
	;is to have it as it happens, not when a buffer is full
	(when *test_progress*
		(print +test_progress (join (map (const str) fields) " "))
		(stream-flush (io-stream 'stdout))))

(defun test-ms ()
	;how long since the run began, as it is said
	(cat (str (/ (- (pii-time) *test_t0*) 1000)) "ms"))

(defun test-done-say (module)
	;a module is done, what it counted and how many of the run are
	(when *test_progress*
		(++ *test_ran*)
		(defq counts (ifn (. *test_done* :find module) (list 0 0 0)))
		(test-say "done" module (first counts) (second counts) (third counts) (test-ms)
			(cat (str *test_ran*) "/" (str *test_to_run*)))))

(defun test-start-say (module)
	;a module goes to be run, and how long it took the last time, if it
	;was ever run here: what reads this can tell from that if it is stuck
	(test-say "start" module (test-ms) (ifn (. *test_last* :find module) "-")))

(defun test-usual (modules)
	; (test-usual modules) -> :nil | ms
	;how long these modules took the last time, :nil if one was not run
	(reduce (# (and %0 (num? (defq ms (. *test_last* :find %1))) (+ %0 ms))) modules 0))

(defun test-checks-read ()
	; (test-checks-read) -> (file ...)
	;the checks the modules out have made since the last second: the
	;latest of each is kept, and said, and the modules that made them
	;given back. Mail is not in order, the highest number is the latest,
	;and a note after a check has the same
	(defq moved (list))
	(while (mail-poll (list *test_checks*))
		(defq msg (mail-read *test_checks*) a (find " " msg) b (find " " msg (inc a)) c (find " " msg (inc b))
			file (slice msg 0 a) n (str-to-num (slice msg (inc a) b)) at (. *test_at* :find file))
		(when (or (not at) (>= n (first at)))
			(. *test_at* :insert file (list n (slice msg (inc b) c) (slice msg (inc c) -1)))
			(unless (find file moved) (push moved file))))
	(each (lambda (file)
			(bind '(n where name) (. *test_at* :find file))
			(test-say "at" file n where name))
		moved)
	moved)

(defun test-at (modules)
	; (test-at modules) -> str
	;where a batch is: its module that is not done, and the check it last
	;made and where, 0 if it has made none
	(defq module (some (# (unless (. *test_done* :find %0) %0)) modules)
		at (if module (. *test_at* :find module)))
	(cond
		((not module) "")
		(at (cat "at " (str (first at)) " " (second at) " " (third at)))
		("at 0")))

(defun test-late-say ()
	;each batch out that has gone past when it was to be done is said to
	;be late, with how long it has been, how long it took the last time,
	;and the check it last made, so a run that hangs says where at once.
	;It is not failed: a module waits for what it tests, and a slow
	;machine is let be slow
	(. *test_out* :each (lambda (cmd out)
			(bind '(t0 usual next) out)
			(when (>= (defq ms (/ (- (pii-time) t0) 1000)) next)
				(elem-set out 2 (* 2 ms))
				(defq modules (ifn (. *test_batches* :find cmd) (list cmd)))
				(test-say "late" (join modules " ")
					(cat (str ms) "ms") (if usual (cat "usual " (str usual) "ms") "usual unknown")
					(test-at modules))))))

(defun test-farm-told (what &optional cmd out)
	;what the farm says of a batch as it goes: it is given to a worker,
	;again if its worker went, or its answer has come, with a line for
	;each module it ran and what that counted, and each second, when what
	;is out and late is said. What failed is said there and then, fail, and
	;what the modules counted is kept, so a run may be stopped to mend it,
	;and the next goes on from there
	(case what
		(:tick
			(defq moved (if *test_checks* (test-checks-read)) heard (list))
			(test-late-say)
			(test-keep-save)
			;the batches heard from, so the farm gives one again only when
			;it has said nothing for its time, not when it is slow
			(if moved (. *test_batches* :each (lambda (batch modules)
						(if (some (# (find %0 modules)) moved) (push heard batch)))))
			heard)
		(:start
			(defq modules (ifn (. *test_batches* :find cmd) (list)) usual (test-usual modules))
			(. *test_out* :insert cmd (list (pii-time) usual
					(if usual (+ (* +test_late_times usual) +test_late_ms) +test_late_unknown)))
			(each (const test-start-say) modules))
		(:done (. *test_out* :erase cmd)
			(each (lambda (line)
					(cond
						((starts-with +test_module_counts line)
							(defq fields (split (slice line (length +test_module_counts) -1) " "))
							(. *test_done* :insert (first fields) (map! (const str-to-num) (list fields) 1))
							(if *test_kept* (test-keep (list (first fields))))
							(test-done-say (first fields)))
						((starts-with +test_fail line) (test-say "fail" (slice line (length +test_fail) -1)))))
				(split (ifn out "") "\n")))))

(defun test-run-counted (file)
	;run a module, and note what it alone counted, and how long it took in
	;ms, of itself, not the wait for a worker. The task of a batch prints
	;that, for the task that farmed it out to note
	(defq watch (if *test_watch* (test-watch (lisp-nodes :t)))
		passes *test_passes* failures *test_failures* skips *test_skips* t0 (pii-time))
	(setq *test_checked* (list))
	(test-run-module file)
	(when watch
		(defq ran (/ (- (pii-time) t0) 1000))
		(bind '(us at times) (test-watched watch))
		(bind '(where name) (test-on-way at *test_checked*))
		(print +test_held_line us " " times " " ran " " file " " where " " name))
	(setq passes (- *test_passes* passes) failures (- *test_failures* failures)
		skips (- *test_skips* skips) t0 (/ (- (pii-time) t0) 1000))
	(if *test_child*
		(print +test_module_counts file " " passes " " failures " " skips " " t0)
		(. *test_done* :insert file (list passes failures skips t0))))

(defun test-run-said (file)
	;a module run here, said as it starts and as it is done
	(test-start-say file)
	(test-run-counted file)
	(test-done-say file))

(defun run-suite (modules &optional verbose frames jobs child all stale watch leaks progress report uncovered)
	; (run-suite modules [verbose frames jobs child all stale watch leaks progress report uncovered]) -> :t | :nil
	;run the modules, at most jobs of them to a task. If they all fit in
	;one batch they run here, one after another. A child is the task of a
	;batch, it ends with a line of counts in place of the summary.
	;A module that has passed, and stands on nothing that has changed
	;since, (test-module-files), is not run, unless all are asked for. With
	;uncovered the files no module assures are listed, (test-uncovered),
	;and none is run. With stale the modules that would be run
	;are listed and none is. With watch each runs alone, and the longest
	;it kept another task waiting, and where, is said at the end, the
	;longest first, (test-watch). With leaks each runs alone, one after another, in a
	;task of its own on this node, and one that leaves the node holding
	;more fails, (test-leak-run). With progress the run says how it goes,
	;(test-say), as it goes, and each check of the modules it farms out.
	;report is the mailbox, in hex, of the task that farmed this one, to
	;mail each check to as it is made
	(setd jobs 1)
	(setq *test_passes* 0 *test_failures* 0 *test_skips* 0
		*test_verbose* verbose *test_frames* frames *test_child* child *test_watch* (and watch child) *test_holds* (list)
		*test_progress* (and progress (not child) (not stale) (not uncovered)) *test_t0* (pii-time) *test_ran* 0
		*test_report* (if report (hex-decode report)) *test_checks* (if *test_progress* (mail-mbox)))
	(defq run modules kept :nil why (Fmap 31))
	(unless child
		(setq kept (test-cache-load))
		;a file that is said to be assured and is not there: it was moved, or
		;it is misspelt, and what stood on it has nothing said for it
		(each (lambda ((module file))
				(setq *test_module* (slice module 6 -6))
				(test-fail "assures" "a file that is there" file))
			(test-covers-read))
		;a path given that is no module, a folder or one misspelt: it had
		;nothing in it to fail, and passed
		(defq lost (filter (# (nand (ends-with ".lisp" %0) (> (age %0) 0))) modules))
		(each (# (setq *test_module* %0) (test-fail "path" "a module of tests, tests/...lisp" "none of that name")) lost)
		(setq modules (filter (# (not (find %0 lost))) modules) run modules)
		(defq base (test-base) base_latest (test-latest base))
		(. *test_planned* :insert +test_under_all base)
		(setq run (filter (lambda (module)
					(defq was (. kept :find module) stands_on (test-module-files module) latest (test-latest stands_on))
					(. *test_planned* :insert module stands_on)
					(if (> (first base_latest) (first latest)) (setq latest base_latest))
					(cond
						;one in tests/release/ is for a release, -a, and no other run
						((and (not all) (starts-with "tests/release/" module))
							(. why :insert module "release") :nil)
						((and was (not all) (>= (first was) (first latest)))
							(setq *test_passes* (+ *test_passes* (elem-get was +test_kept_passes))
								*test_failures* (+ *test_failures* (elem-get was +test_kept_failures))
								*test_skips* (+ *test_skips* (elem-get was +test_kept_skips)))
							(. why :insert module "cached")
							:nil)
						;run, with all, or no result of it is kept, it was never run,
						;or it failed the last time, or a file it stands on has
						;changed since, and which
						((. why :insert module (cond (all "all") ((not was) "unkept")
									((= (first was) +test_failed) "failed") ((= (first was) +test_not_run) "unrun")
									((cat "changed " (second latest))))))))
				modules)))
	;what is to run, and why, and what is as it was, and how long each
	;took the last time
	(when *test_progress*
		(setq *test_last* (Fmap 31))
		(when kept (. kept :each (# (if (> (length %1) +test_kept_ms) (. *test_last* :insert %0 (elem-get %1 +test_kept_ms))))))
		(setq *test_to_run* (length run))
		(test-say "plan" (length run) (length (filter (# (eql (. why :find %0) "cached")) modules)) (length modules))
		(each (lambda (module)
				(defq said (ifn (. why :find module) "all"))
				(cond
					((eql said "cached") (test-say "cached" module))
					((eql said "release") (test-say "skipped" module "release"))
					((test-say "dirty" module said))))
			modules))
	(when uncovered
		(each (lambda ((ms n file)) (print (pad (str (/ ms 1000)) 6) "s " (pad (str n) 4) " " file))
			(test-uncovered (filter (# (not (starts-with "tests/release/" %0))) modules) kept))
		(test-cache-save kept)
		(setq run (list)))
	(when stale
		(each (# (print %0 " " (. why :find %0))) run)
		(test-cache-save kept)
		(setq run (list)))
	;it is said of each that it has not run, till it has
	(unless (or child stale uncovered) (test-keep-begin kept run) (test-keep-save :t))
	;what a module has proved of each file goes, if it is to prove it all
	(and all (not child) (each (# (pii-remove (test-proofs-path %0))) run))
	;services the modules rely on
	(unless (or child (empty? run)) (open-child "service/lock/app.lisp" +kn_call_run))
	;a module in tests/solo/ changes the network, adds a node say, which
	;would upset the others, so those run here, one at a time, at the end
	(defq solo (filter (# (or (starts-with "tests/solo/" %0) (starts-with "tests/release/" %0))) run)
		others (filter (# (nor (starts-with "tests/solo/" %0) (starts-with "tests/release/" %0))) run))
	;batches of modules farmed out, each a task of its own, so this one is
	;free to say as they go which are late; the results in module order
	(defq opts (cat " -c -j " (str jobs) (if verbose " -v" "") (if frames " -f" "")
			(if *test_checks* (cat " -r " (hex-encode *test_checks*)) ""))
		;not a library's name: a local of that name in a file a test reads is
		;then this, laid in as it is read
		test_farm (lambda (parts retry &optional more)
			(defq cmds (map (# (cat "tests" opts (ifn more "") " " (join %0 " "))) parts) outs (Fmap 31))
			;which modules each batch is, for what is said as it goes
			(setq *test_batches* (Fmap 31))
			(each (# (. *test_batches* :insert %0 %1)) cmds parts)
			(each (lambda ((cmd out)) (. outs :insert cmd out))
				(pipe-farm (cat cmds) retry (if *test_progress* (const test-farm-told))))
			(each (# (test-collect %0 (. outs :find %0))) cmds)
			;a batch with no result, its modules are said to be lost
			(each (# (unless (. *test_done* :find %0) (test-say "lost" %0 (test-ms)))) (flatten parts))))
	(cond
		((and leaks (not child))
			(each (const test-leak-run) others))
		(child (each (const test-run-said) others))
		;one at a time: what held the node up is then this one's. Not those
		;that change the network, they count what is on the nodes
		(watch (each (# (test_farm (list (list %0)) +test_retry " -w")) others))
		((nempty? others) (test_farm (partition others jobs) +test_retry)))
	;those that change the network one at a time, each farmed alone. One is
	;given to a new worker only if it is long past its own time, as one of
	;minutes, a desktop's apps opened over and over, is not to be run again
	;beside itself
	(if child (each (const test-run-said) solo)
		(each (# (test_farm (list (list %0))
					(max +test_retry (* 20000 (ifn (test-usual (list %0)) 0)))))
			solo))
	;what ran to its end is kept, and how long it took. What failed is kept
	;as run in no run, so it is run again the next time, whatever has
	;changed: what is kept of it is the time. So is one that did not run to its end
	(unless (or child stale uncovered)
		(test-keep run)
		(test-keep-save :t))
	(if frames (setq *stack_frame* :nil))
	(test-say "end" (test-ms))
	(cond
		(child (print +test_counts *test_passes* " " *test_failures* " " *test_skips*))
		((or stale uncovered))
		(:t (if *test_verbose* (print))
			(print "=== Test Summary ===")
			(print "Modules: " (length modules)
				(if (= (length run) (length modules)) ""
					(cat ", " (str (length run)) " run, " (str (- (length modules) (length run)))
						" as they were")))
			(print "Passed: " *test_passes*)
			(print "Failed: " *test_failures*)
			(print "Skipped: " *test_skips*)
			(if watch (test-holds-say *test_holds*))
			(print "RESULT: " (if (= *test_failures* 0) "SUCCESS" "FAILURE"))))
	(= *test_failures* 0))
