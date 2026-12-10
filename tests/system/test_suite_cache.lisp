;the cache of results of the suite itself, tests/suite.inc
(report-header "System: the cache of test results")

;what a file names. An import beside it, an import by its whole path, a
;file a string has the path of, and a command a string starts with or has
;after a |, on a line that runs a command line. A file that is not there
;is not named, nor is the file itself. Nor a folder, nor anything of
;.git/, nor a test module a string names, nor a command a check's name
;starts with: prose
(defq sc_names (test-file-scan "tests/system/test_suite_cache.lisp" (join (list
				"(import \q./test_pipe.lisp\q)"
				"(import \qlib/files/files.inc\q)"
				"(import \qlib/no/such/file.inc\q)"
				"(defq a (load \qapps/demos/surface/surface.shader\q) b {cmd/tests.lisp})"
				"(pipe-run \qsort -r | head -n 2\q print)"
				"(defq me \qtests/system/test_suite_cache.lisp\q)"
				"(defq no_string (+ 1 2) path lib/task/pipe.inc)"
				"(defq folders (list \qlib/\q \q/\q \qobj/\q) index \q.git/index\q)"
				"(defq other \qtests/core/test_flow_edges.lisp\q)"
				"(assert-eq \qmake it, the latest with key one\q 1 1)") "\n")))
(assert-list-eq "what a file names"
	'("apps/demos/surface/surface.shader" "cmd/head.lisp" "cmd/sort.lisp" "cmd/tests.lisp"
		"lib/files/files.inc" "tests/system/test_pipe.lisp")
	(sort (cat sc_names)))
;a file that runs a command line it is handed, in a name, a helper of its
;own: then every string of it a command starts is a command line, prose too
(defq sc_held (test-file-scan "tests/system/test_suite_cache.lisp" (join (list
				"(defun run (cmdline) (pipe-run cmdline print))"
				"(run \qwc -l\q)"
				"(run (cat \qecho \q word))") "\n")))
(assert-list-eq "what a file that runs a command line in a name names"
	'("cmd/echo.lisp" "cmd/wc.lisp") (sort (cat sc_held)))

;what is known of a file, when it was changed, a hash, and what it names
(defq sc_info (test-file-info "lib/crypto/poly1305.inc"))
(assert-eq "three things known of a file" 3 (length sc_info))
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
(defq sc_on (test-stands-on (list "tests/crypto/test_aead.lisp")))
(each (# (assert-true (cat "the tests of sealing stand on " %0) (find %0 sc_on)))
	'("tests/crypto/test_aead.lisp" "lib/crypto/aead.inc" "lib/crypto/chacha20.inc"
		"lib/crypto/poly1305.inc" "lib/crypto/sha256.inc"))
(assert-true "and not on the shaders" (not (find "lib/gpu/vp.inc" sc_on)))
(assert-list-eq "sorted" (sort (cat sc_on)) sc_on)

;the key of a module is the same while nothing under it changes, another
;module has another, and so has another base
(defq sc_base (test-base) sc_key (test-key "tests/crypto/test_aead.lisp" sc_base))
(assert-eq "a key of 32 hex digits" 32 (length sc_key))
(assert-eq "the same key again" sc_key (test-key "tests/crypto/test_aead.lisp" sc_base))
(assert-true "another module, another key"
	(not (eql sc_key (test-key "tests/crypto/test_poly1305.lisp" sc_base))))
(assert-true "another base, another key"
	(not (eql sc_key (test-key "tests/crypto/test_aead.lisp" (cat sc_base "x")))))

;a module that finds what it looks at as it runs stands on the files of
;each folder it says it looks through, of the ends it says, and on no
;other; one that says none stands on none of them
(defq sc_of (test-files-of (cat "(print 1)\n" +test_files_of "docs/diagrams .cwb\n;a comment")))
(assert-true "the files of the folder it says" (find "docs/diagrams/aead_seal.cwb" sc_of))
(assert-true "of the ends it says alone" (every (# (ends-with ".cwb" %0)) sc_of))
(assert-list-eq "and none of a text that says none" '() (test-files-of "(print 1)\n;stands on"))
(assert-true "a module that looks through the diagrams stands on them"
	(find "docs/diagrams/aead_seal.cwb" (test-module-files "tests/system/test_cwb_diagram.lisp")))
(assert-true "and one that does not, not"
	(not (find "docs/diagrams/aead_seal.cwb" (test-module-files "tests/crypto/test_aead.lisp"))))
