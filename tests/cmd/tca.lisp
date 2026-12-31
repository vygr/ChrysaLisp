;what the tca command says of a source file and a test module made here
(report-header "tca: has each public function a test")

(import "lib/task/pipe.inc")

(defq tc_base (cat "tests/scratch/tmp_tca_" (str (pii-pid)) "_") tc_made (list))

(defun tc-file (name text)
	; (tc-file name text) -> path
	(save text (defq path (cat tc_base name)))
	(push tc_made path)
	path)

(defun tc-run (cmdline)
	; (tc-run cmdline) -> lines
	;what it says, the path of the files made here left out
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(map (# (if (starts-with tc_base %0) (slice %0 (length tc_base) -1) %0))
		(filter (const nempty?) (split (apply (const cat) (cat (list "") out)) "\n"))))

;a module, one that exports nothing, and a program
(defq tc_module (tc-file "module.inc" {(env-push)
(defun tc-inner (x) x)
(defun tc-lone (x) x)
(defun tc-first (x) (tc-inner x))
(defun tc-second (x) (tc-third x))
(defun tc-third (x) x)
(defun tc-fourth (x) "tc-fourth")
;tc-fifth is only said here
(defmacro tc-fifth (x) x)
(defun tc-sixth (x) x)
(defclass Tc-seen () :nil
	(defmethod :tc_one () :t)
	(defmethod :tc_two () :t)
	(defmethod :tc_three () :t)
	(defgetmethod :tc_field))
(defclass Tc-hidden () :nil
	(defmethod :tc_four () :t))
(export-symbols '(tc-first tc-second tc-third tc-fourth tc-fifth tc-sixth))
(export-classes '(Tc-seen))
(env-pop)
})
	tc_plain (tc-file "plain.inc" {(defun tc-first (x) x)
(defun tc-loaded (x) x)
(defq tc_table (tc-loaded 1) tc_names '(tc-named-in-a-list))
(defun tc-named-in-a-list (x) x)
(defmacro tc-made (n)
	(static-qq (defun ,n () :nil)))
(defun tc-outer ()
	(defun tc-nested () :nil))
})
	tc_program (tc-file "program.lisp" {(defun tc-work (x) x)
(defun main () (tc-work ".lisp"))
})
	tc_test (tc-file "test.lisp" {;tc-third tc-fourth
(defun tc-try (object method) (. object method))
(assert-eq "tc-fifth is a word here" 1 (tc-first 1))
(assert-true "a method" (. (Tc-seen) :tc_one))
(assert-true "one given to a helper" (tc-try (Tc-seen) :tc_two))
(assert-true "a key that is no method" (eql :tc_three :nil))
(defun tc-by (x) (tc-second x))
(defq tc_out (tc-sixth 1))
(assert-true "by a function of its own" (tc-by 1))
}))

(assert-list-eq "a module: what it exports, and how each is tested"
	'("module.inc (6) function tc-third, only reached"
		"module.inc (7) function tc-fourth, not tested"
		"module.inc (9) macro tc-fifth, not tested"
		"module.inc (10) function tc-sixth, only used"
		"module.inc (14) method Tc-seen :tc_three, not tested"
		"module.inc (15) method Tc-seen :get_tc_field, not tested"
		"module.inc: 11 public, 5 tested, 1 only used, 1 only reached, 4 not tested")
	(tc-run (cat "tca -t " tc_test " " tc_module)))

(assert-list-eq "-s, only the counts"
	'("module.inc: 11 public, 5 tested, 1 only used, 1 only reached, 4 not tested")
	(tc-run (cat "tca -s -t " tc_test " " tc_module)))

(defq tc_said (tc-run (cat "tca -v -t " tc_test " " tc_module)))
(assert-list-eq "-v: one that is tested, a private one that is used and one that is not, and a method of a class not exported" '()
	(filter (# (not (find %0 tc_said))) '("module.inc (4) function tc-first, tested"
		"module.inc (2) private function tc-inner, only reached" "module.inc (3) private function tc-lone, not tested"
		"module.inc (17) private method Tc-hidden :tc_four, not tested")))

(assert-list-eq "no exports: all at the top level, called as it loads or only in a list"
	'("plain.inc (2) function tc-loaded, only reached"
		"plain.inc (4) function tc-named-in-a-list, not tested"
		"plain.inc (5) macro tc-made, not tested"
		"plain.inc (7) function tc-outer, not tested"
		"plain.inc: 5 public, 1 tested, 0 only used, 1 only reached, 3 not tested")
	(tc-run (cat "tca -t " tc_test " " tc_plain)))

(assert-list-eq "a program: its main, and a string that is only like a path"
	'("program.lisp (2) function main, not tested"
		"program.lisp: 1 public, 0 tested, 0 only used, 0 only reached, 1 not tested")
	(tc-run (cat "tca -t " tc_test " " tc_program)))

;by the names of the tree, a file with this for its module, by both ways of
;writing its path
(defq tc_own '("cmd/tca.lisp: 1 public, 1 tested, 0 only used, 0 only reached, 0 not tested"))
(assert-list-eq "this command, by this module" tc_own (tc-run "tca -s cmd/tca.lisp"))
(assert-list-eq "paths from stdin" tc_own (tc-run "echo cmd/tca.lisp | tca -s"))
(assert-list-eq "a test module is not a source file" '() (tc-run "tca tests/cmd/tca.lisp"))
;and anything it says that is not of the file, an error say
(assert-list-eq "a native, by the name (ffi) gives it" '("class/num/lisp.vp (43) native class/num/lisp_add, tested")
	(filter (# (or (found? %0 "/lisp_add,") (not (starts-with "class/num/lisp.vp" %0)))) (tc-run "tca -v class/num/lisp.vp")))

(each (const pii-remove) tc_made)
