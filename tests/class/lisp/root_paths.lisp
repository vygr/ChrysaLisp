(report-header "File System & Paths")

; --- age ---
; Should be > 0 for existing file
(assert-true "age" (> (age "README.md") 0))

; --- load-stream ---
(defq ls (load-stream "README.md"))
(assert-true "load-stream" (not (nil? ls)))

; --- path functions ---
(assert-true "path-to-file" (str? (path-to-file)))
(assert-eq "path-to-relative: child" "b" (path-to-relative "tmp/a/b" "tmp/a"))
(assert-eq "path-to-relative: same level" "./b" (path-to-relative "tmp/b" "tmp/a"))
(assert-eq "path-to-relative: up levels" "././c" (path-to-relative "tmp/c" "tmp/a/b"))

(assert-eq "path-to-absolute: simple" "tmp/a/b" (path-to-absolute "./b" "tmp/a/c"))
(assert-eq "path-to-absolute: nested" "tmp/a/b" (path-to-absolute "././b" "tmp/a/b/c"))
(assert-eq "path-to-absolute: dir" "tmp/a" (path-to-absolute "." "tmp/a/c"))
(assert-eq "path-to-absolute: up" "tmp" (path-to-absolute "./." "tmp/a/c"))
(assert-error "path-to-absolute: past the top" (path-to-absolute "./././x" "a/b") {No relative path !})

;a path's parts, and those of one that lacks them
(test-cases
	(path-name "apps/x/y.wav") "y.wav"	(path-name "y.wav") "y.wav"
	(path-dir "apps/x/y.wav") "apps/x"	(path-dir "y.wav") ""
	(path-ext "apps/x/y.tar.gz") ".gz"	(path-ext ".gitignore") ""	(path-ext "a.b/c") ""
	(path-stem "apps/x/y.wav") "y"		(path-stem ".gitignore") ".gitignore")

;what is only like a path, or a form, is none, and not an error
(assert-eq "the whole of a path from where a file is" "apps/a/x.inc" (path-whole "./x.inc" "apps/a/b.lisp"))
(assert-eq "none of one that goes up past the top" :nil (path-whole "../../../../x.inc" "a/b.lisp"))
(assert-list-eq "the first form of a text" '(a (b 1)) (read-form "(a (b 1)) c"))
(assert-eq "none of one with a bracket short" :nil (read-form "(a (b 1)"))
