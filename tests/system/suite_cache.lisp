;what the suite runs again and what it does not, tests/suite.inc
;assures tests/suite cmd/tests
(report-header "System: what the suite runs again")

;what a file names. An import beside it, an import by its whole path, a
;file a string has the path of, and a command a string starts with or has
;after a |, on a line that runs a command line. A file that is not there
;is not named, nor is the file itself. Nor a folder, nor anything of
;.git/, nor a test module a string names, nor a command a check's name
;starts with: prose
(defq sc_names (test-file-scan "tests/system/suite_cache.lisp" (join (list
				"(import \q././lib/task/pipe.lisp\q)"
				"(import \qlib/files/files.inc\q)"
				"(import \qlib/no/such/file.inc\q)"
				"(defq a (load \qapps/demos/surface/surface.shader\q) b {cmd/tests.lisp})"
				"(pipe-run \qsort -r | head -n 2\q print)"
				"(defq me \qtests/system/suite_cache.lisp\q)"
				"(defq no_string (+ 1 2) path lib/task/pipe.inc)"
				"(defq folders (list \qlib/\q \q/\q \qobj/\q) index \q.git/index\q)"
				"(defq other \qtests/class/lisp/root_flow.lisp\q)"
				"(assert-eq \qmake it, the latest with key one\q 1 1)") "\n")))
(assert-list-eq "what a file names"
	'("apps/demos/surface/surface.shader" "cmd/head.lisp" "cmd/sort.lisp" "cmd/tests.lisp"
		"lib/files/files.inc" "tests/lib/task/pipe.lisp")
	(sort (cat sc_names)))
;a file that runs a command line it is handed, in a name, a helper of its
;own: then every string of it a command starts is a command line, prose too
(defq sc_held (test-file-scan "tests/system/suite_cache.lisp" (join (list
				"(defun run (cmdline) (pipe-run cmdline print))"
				"(run \qwc -l\q)"
				"(run (cat \qecho \q word))") "\n")))
(assert-list-eq "what a file that runs a command line in a name names"
	'("cmd/echo.lisp" "cmd/wc.lisp") (sort (cat sc_held)))

;what is known of a file, when it was changed, a hash, and what it names
(defq sc_info (test-file-info "lib/crypto/poly1305.inc"))
(assert-eq "all that is known of a file" +test_file_size (length sc_info))
(assert-eq "when it was changed" (age "lib/crypto/poly1305.inc") (first sc_info))
(assert-eq "a hash of 32 hex digits" 32 (length (second sc_info)))
(assert-list-eq "it has no imports, it names only the native function it calls"
	'("lib/crypto/lisp.vp#poly1305_blocks") (third sc_info))
;the native code under everything is the core's, a library's is only under
;what calls it, by the function: a change to AES is not a change to SHA-256
(assert-true "no library's native code is under every module"
	(notany (# (and (starts-with "lib/" %0) (ends-with ".vp" %0))) (test-core)))
(defq sc_aes (split (test-native-text "lib/crypto/lisp.vp" "aes_ctr_xor") "\n"))
(assert-true "a native function is its own block, and not the others of its file"
	(and (some (# (test-def-func? %0 "aes_ctr_xor")) sc_aes)
		(notany (# (test-def-func? %0 "sha256_blocks")) sc_aes)))
(assert-true "a native function stands on what its file includes, the macros of its code"
	(find "apps/games/spectrum/z80.inc" (third (test-file-info "apps/games/spectrum/lisp_run.vp#zx_run"))))
(assert-eq "a file that is not Lisp names nothing" 0
	(length (third (test-file-info "apps/demos/surface/surface.shader"))))
(assert-eq "a file that is not there has an age of 0" 0 (first (test-file-info "lib/no/such/file.inc")))

;what a module stands on is all it names, and they name, sorted
(defq sc_on (test-stands-on (list "tests/lib/crypto/aead.lisp")))
(each (# (assert-true (cat "the tests of sealing stand on " %0) (find %0 sc_on)))
	'("tests/lib/crypto/aead.lisp" "lib/crypto/aead.inc" "lib/crypto/chacha20.inc"
		"lib/crypto/poly1305.inc" "lib/crypto/sha256.inc"))
(assert-true "and not on the shaders" (not (find "lib/gpu/vp.inc" sc_on)))
(assert-list-eq "sorted" (sort (cat sc_on)) sc_on)

;what a module says it assures besides what it has the name of: any number
;to a line, and of lines, and only a line that starts so
(assert-list-eq "the names a module says it assures" '("lib/a" "lib/b" "lib/c")
	(test-assured "(print 1)\n;assures lib/a lib/b\n ;assures lib/no\n;assures lib/c\n;it assures lib/no"))
(assert-list-eq "of a module that says none" '() (test-assured "(print 1)\n;a comment"))
(assert-list-eq "a module that is :nil" '(":nil") (test-assured ":nil\n"))
(assert-list-eq "and one that is :t says no other name" '() (test-assured ":t\n"))

;the files a name is of, and those a module has the name of
(test-cases
	(test-named "lib/crypto/sha256") '("lib/crypto/sha256.inc")
	(test-named "lib/crypto/lisp") '("lib/crypto/lisp.vp")
	(sort (test-named "gui/font/lisp")) '("gui/font/lisp.inc" "gui/font/lisp.vp")
	(sort (test-named "class/pmap")) '("class/pmap/class.inc" "class/pmap/class.vp" "class/pmap/lisp.vp" "class/pmap/struct.inc")
	(test-named "lib/no_such") '()
	(test-name-of "tests/lib/crypto/sha256.lisp") '("lib/crypto/sha256.inc")
	(test-name-of "tests/lib/crypto/sha256_of_much.lisp") '("lib/crypto/sha256.inc")
	(test-name-of "tests/lib/collections/tree_node.lisp") '("lib/collections/tree_node.inc")
	(test-name-of "tests/lib/collections/tree_edges.lisp") '("lib/collections/tree.inc")
	(test-name-of "tests/system/apps.lisp") '())
(assert-true "what a module assures is what it has the name of and what it says besides"
	(every (# (find %0 (test-cover-of "tests/lib/crypto/x25519.lisp"))) '("lib/crypto/x25519.inc" "lib/crypto/hkdf.inc")))

;with no file covered all that a file names, at any depth, is stood on.
;Covers of the test's own, and three files that import in a row, sealing
;on ChaCha20 on its native
(defq sc_aead "tests/lib/crypto/aead.lisp" sc_chacha "lib/crypto/chacha20.inc" sc_mine "tests/a/mine.lisp"
	sc_native (first (filter (# (find "#" %0)) (third (test-file-info sc_chacha))))
	sc_covers *test_covers*)
(defun sc-on (module &rest covers)
	;what the tests of sealing stand on as module, with these covers, a
	;file and the module that assures it, and no others
	(setq *test_covers* (Fmap 11))
	(each (lambda ((file by)) (. *test_covers* :insert file (list by))) (partition covers 2))
	(defq on (test-stands-on (list sc_aead) module))
	(setq *test_covers* sc_covers)
	on)
(assert-true "with no cover it stands on a file it names, and on what that names"
	(and (find sc_chacha (sc-on sc_aead)) (find sc_native (sc-on sc_aead))))
(assert-true "it does not stand on a file another module assures"
	(not (find sc_chacha (sc-on sc_aead sc_chacha sc_mine))))
(assert-true "nor on what is under it, if there is no other way to that"
	(not (find sc_native (sc-on sc_aead sc_chacha sc_mine))))
(assert-true "it does still stand on the files no module assures"
	(find "lib/crypto/poly1305.inc" (sc-on sc_aead sc_chacha sc_mine)))
(assert-true "the module that assures a file stands on it, and on what is under it"
	(and (find sc_chacha (sc-on sc_aead sc_chacha sc_aead)) (find sc_native (sc-on sc_aead sc_chacha sc_aead))))
(assert-true "a native is covered with all of its file"
	(not (find sc_native (sc-on sc_aead (slice sc_native 0 (find "#" sc_native)) sc_mine))))
(assert-true "or by itself"
	(not (find sc_native (sc-on sc_aead sc_native sc_mine))))

;a file has changed in the run its content was first seen to be other than
;it was, and in no other: read again with the same in it, it has not
(defq sc_file (cat "tests/scratch/tmp_suite_cache_" (str (pii-time)) ".inc") sc_serial *test_serial*)
(defun sc-changed (serial text)
	;the run the file is said to have changed in, looked at in this run
	;with this in it, whatever its time says
	(if text (save text sc_file))
	(setq *test_serial* serial)
	(if (defq info (. *test_files* :find sc_file)) (elem-set info +test_file_age -1))
	(defq changed (elem-get (test-file-info sc_file) +test_file_changed))
	(setq *test_serial* sc_serial)
	changed)
(assert-eq "a file first seen has changed in that run" 5 (sc-changed 5 "(print 1)\n"))
(assert-eq "not in a later one with the same in it" 5 (sc-changed 7 "(print 1)\n"))
(assert-eq "in the one that finds other in it" 8 (sc-changed 8 "(print 2)\n"))
(assert-list-eq "the latest change to any of some files, and the file" (list 8 sc_file)
	(progn (each (# (elem-set (test-file-info %0) +test_file_changed 3)) (list sc_chacha sc_aead))
		(test-latest (list sc_chacha sc_file sc_aead))))
(pii-remove sc_file)

;a run that is stopped: what ran is kept, what did not is to run, whatever it was before
(defq sc_was *test_kept* sc_done *test_done* sc_kept (Fmap 11) sc_more *test_unsaved* sc_at *test_saved*
	sc_ran (# (elem-get (. sc_kept :find %0) +test_kept_ran)))
(each (# (. sc_kept :insert %0 (list 3 10 0 0 500))) '("a" "b" "c" "d"))
(test-keep-begin sc_kept '("a" "b" "c" "e"))
(assert-list-eq "none of those to run has yet, the other is as it was" (list +test_not_run +test_not_run +test_not_run 3) (map sc_ran '("a" "b" "c" "d")))
(assert-eq "how long one took is kept" 500 (elem-get (. sc_kept :find "a") +test_kept_ms))
(setq *test_done* (Fmap 11))
(. *test_done* :insert "a" (list 12 0 1 700))
(. *test_done* :insert "b" (list 11 1 0 800))
(test-keep '("a" "b" "c"))
(assert-list-eq "one that passed did so in this run, one failed, one is still to run"
	(list *test_serial* +test_failed +test_not_run) (map sc_ran '("a" "b" "c")))
(assert-list-eq "with what it counted, and how long it took" (list *test_serial* 12 0 1 700) (. sc_kept :find "a"))
;what holds a node up: how long, and the check that was next
(defq sc_watch (test-watch (list (task-nodeid))) sc_t (pii-time))
(task-sleep 50000)
(defq sc_held (pii-time))
(while (< (- (pii-time) sc_held) 300000))
(task-sleep 50000)
(bind '(sc_us sc_from sc_times) (test-watched sc_watch))
(assert-true "a task that gives no way for 300 ms holds its node as long, a hundredth for when it is looked at" (>= sc_us 280000))
(assert-true "it is once at least that it was long" (>= sc_times 1))
(assert-true "and it began when it did, or was looked at" (>= sc_from sc_t))
(defq sc_checks '((100 "a.lisp:1" "one") (200 "a.lisp:2" "two") (300 "a.lisp:3" "three")))
(assert-list-eq "the check it was on its way to is the next made" '("a.lisp:2" "two") (test-on-way 150 sc_checks))
(assert-list-eq "with none after, it was on the way to its end" '("-" "its end") (test-on-way 301 sc_checks))
;a small machine is not given the 3D demos, and is given all the rest
(defq sc_all (test-modules) sc_small (test-modules-here :t))
(assert-true "a small machine has none of the 3D demos' tests" (notany (# (starts-with +test_demos %0)) sc_small))
(assert-list-eq "and all of the others" (filter (# (not (starts-with +test_demos %0))) sc_all) sc_small)
(assert-eq "one that is not has them all, an emulated CPU is small" (if (test-small?) (length sc_small) (length sc_all))
	(length (test-modules-here)))
;one that passed on a file edited since the run was planned may have run
;on what is put back by now: it is to run
(defq sc_trial (cat "tests/scratch/tmp_suite_trial_" (str (pii-time)) ".inc"))
(save "(print 1)\n" sc_trial)
(test-file-info sc_trial)
(. *test_planned* :insert "a" (list sc_trial))
(test-keep '("a"))
(assert-eq "a file as it was planned on" *test_serial* (sc_ran "a"))
(elem-set (. *test_files* :find sc_trial) +test_file_age 1)
(test-keep '("a"))
(assert-eq "and one written since" +test_not_run (sc_ran "a"))
(. *test_planned* :erase "a")
(pii-remove sc_trial)
(setq *test_kept* sc_was *test_done* sc_done *test_unsaved* sc_more *test_saved* sc_at)

;a list of paths is kept with never nothing between two tabs
(test-cases
	(test-paths (test-paths-text '())) '()
	(test-paths (test-paths-text '("a/b.inc"))) '("a/b.inc")
	(test-paths (test-paths-text '("a/b.inc" "c.vp#d"))) '("a/b.inc" "c.vp#d"))

;everything that is said to be assured is there
(assert-list-eq "nothing is assured that is not there" '() (test-covers-read))
(assert-true "the suite is assured by this" (find "tests/system/suite_cache.lisp" (. *test_covers* :find "tests/suite.inc")))
(setq *test_covers* sc_covers)

;a module that finds what it looks at as it runs stands on the files of
;each folder it says it looks through, of the ends it says, and on no
;other; one that says none stands on none of them
(defq sc_of (test-files-of (cat "(print 1)\n" +test_files_of "docs/diagrams .cwb\n;a comment")))
(assert-true "the files of the folder it says" (find "docs/diagrams/aead_seal.cwb" sc_of))
(assert-true "of the ends it says alone" (every (# (ends-with ".cwb" %0)) sc_of))
(assert-list-eq "and none of a text that says none" '() (test-files-of "(print 1)\n;stands on"))
(assert-true "a module that looks through the diagrams stands on them"
	(find "docs/diagrams/aead_seal.cwb" (test-module-files "tests/lib/cwb/diagram.lisp")))
(assert-true "and one that does not, not"
	(not (find "docs/diagrams/aead_seal.cwb" (test-module-files "tests/lib/crypto/aead.lisp"))))

;what a module has proved of files a file at a time, by a file that proves
;them: what is in each is what counts, not when it was written, so a proof
;brought from another machine holds. As if by a module of another name, its
;proofs its own
(defq sc_me *test_file* *test_file* "tests/system/suite_cache_proofs.lisp"
	sc_by "tests/scratch/suite_cache_by.inc" sc_one "tests/scratch/suite_cache_one.inc" sc_two "tests/scratch/suite_cache_two.inc"
	sc_both (list sc_one sc_two))
(each (const save) '("(print 0)\n" "(print 1)\n" "(print 2)\n") (list sc_by sc_one sc_two))
(assert-list-eq "nothing is proved at first" sc_both (test-unproven sc_both sc_by))
(test-proven (list sc_one) sc_by)
(assert-list-eq "what is not proved, and no other" (list sc_two) (test-unproven sc_both sc_by))
(test-proven sc_both sc_by)
(assert-list-eq "all are" '() (test-unproven sc_both sc_by))
(task-sleep 1100000)
(save "(print 1)\n" sc_one)
(save "(print 0)\n" sc_by)
(assert-list-eq "written again the same, still proved" '() (test-unproven sc_both sc_by))
(save "(print 3)\n" sc_one)
(assert-list-eq "one that is other than it was is not" (list sc_one) (test-unproven sc_both sc_by))
(save "(print 1)\n" sc_one)
(assert-list-eq "put back, it is" '() (test-unproven sc_both sc_by))
(save "(print 4)\n" sc_by)
(assert-list-eq "none is, by another than proved them" sc_both (test-unproven sc_both sc_by))
(save "(print 5)\n" sc_two)
(test-proven sc_both sc_by)
(assert-list-eq "one edited after it was looked at is not proved" (list sc_two) (test-unproven sc_both sc_by))
(each (const pii-remove) (list sc_by sc_one sc_two (test-proofs-path *test_file*)))
(setq *test_file* sc_me)
