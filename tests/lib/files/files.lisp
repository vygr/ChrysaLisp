(report-header "Files: what a source file imports and makes, one of the host copied over another, how long it is, and that said")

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

(defq fc_from (cat "tests/scratch/copy_" (str (pii-pid)) ".txt") fc_to (cat fc_from ".to"))
;more than the piece a copy reads at a time, and not a whole number of them
(defq fc_text (pad "" 150001 "copied over "))
(save fc_text fc_from)
(save (pad "" 200000 "x") fc_to)
(assert-eq "a file copied over a longer one says so" :t (file-copy fc_from fc_to))
(assert-true "and is it, to its end" (eql fc_text (load fc_to)))
(assert-eq "one that is not there is not copied" :nil (file-copy (cat fc_from ".none") fc_to))
(assert-true "and what was there is as it was" (eql fc_text (load fc_to)))
(assert-eq "how long it is" 150001 (file-size fc_to))
(assert-eq "and one that is not there is of no length" 0 (file-size (cat fc_from ".none")))
(each (const pii-remove) (list fc_from fc_to))
(assert-list-eq "a size as a person says it, to a tenth" '("0 B" "1023 B" "1.0 KB" "146.4 KB" "1.0 MB" "4.0 GB")
	(map (const size-said) '(0 1023 1024 150001 1048576 4294967296)))
;a file of its own in the folder the apps keep what they made in
(defq fl_made (cat "cache/files_test_" (str (pii-pid)) ".txt"))
(save "made" fl_made)
(assert-list-eq "the files of the tree are without what the apps made, which are there if asked for" '(:nil :t)
	(list (some (# (if (starts-with "./cache/" %0) %0)) (files-all "."))
		(if (find fl_made (files-all "cache")) :t)))
(pii-remove fl_made)
