(report-header "includes: the files a VP file needs, no more and no fewer")
(import "lib/task/pipe.inc")

(defun ic-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;a file of this run's own, by its pid: it calls :num and :pmap, uses a colour,
;names :list in a comment alone, and includes :list and not the others. Of its
;own functions one calls the class it is given, :float, and one is given :out, a
;name that is no class there
(defq ic_file (cat "tests/scratch/test_includes_" (str (pii-pid)) ".vp")
	ic_body "\n(defun ic-make (cls)\n\t(call cls :create '(:r0) '(:r0)))\n(defun ic-path (name)\n\t(fn-bind (f-path :num name) :r0))
(def-func 'tests/scratch/ic)\n\t;(call :list :create '() '(:r0))\n\t(entry :num '(:r0))
	(call :pmap :ref '(:r0))\n\t(ic-make :float)\n\t(ic-path :out)\n\t(vp-cpy-cr +argb_black :r1)\n\t(exit :num '(:r0))\n\t(vp-ret)\n(def-func-end)\n"
	;that of :num is brought in by that of :pmap, a list, so it is not asked for
	ic_needs '("class/float/class.inc" "class/pmap/class.inc" "lib/asm/func.inc" "lib/consts/colors.inc")
	ic_said (cat "File: " ic_file "\nIncludes:\nclass/list/class.inc\nlib/asm/func.inc\nRequires:\n" (join ic_needs "\n") "\n"))
(save (cat "(include \qlib/asm/func.inc\q)\n(include \qclass/list/class.inc\q)\n" ic_body) ic_file)

(assert-eq "what it has and what it needs, said, and written" ic_said (ic-out (cat "includes -w " ic_file)))
(defq ic_lines (split (load ic_file) "\n"))
(assert-eq "the assembler's own first" "(include \qlib/asm/func.inc\q)" (first ic_lines))
(assert-list-eq "each it needs, once" (map (# (cat "(include \q" %0 "\q)")) ic_needs)
	(sort (filter (# (starts-with "(include" %0)) ic_lines) (const cmp)))
(assert-true "and the rest of the file as it was" (ends-with ic_body (load ic_file)))
(assert-eq "after that there is nothing to say" "" (ic-out (cat "includes " ic_file)))

(pii-remove ic_file)
