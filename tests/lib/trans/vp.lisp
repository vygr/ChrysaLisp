(report-header "VP as text: what is written of a function, read back, and what can not be written")

;the assembler whole, as a source file has it, for the CPU this node is on
(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
(defq vx_dir "tests/scratch/" vx_file (cat "tmp_vp_" (str (pii-pid))))
(defq vx_said (within-compile-env (lambda ()
	(include "lib/asm/func.inc")
	(defun vx-throws (form) (if (catch (progn (vp-portable form) :nil) (found? (str %0) "VP not portable")) :t :nil))
	;a label's place, - the symbol and not the function of it
	(defq place (list '- '_0 '*pc*)
		insts (list '(label '_0) (list 'add-cr (list + 40 2) :r1) '(string "a (b)") (list 'byte place) '(ret)) was (str insts)
		entry (list "tests/vx_one" insts '(1 "two")) text (vp-entry-text entry))
	(save (cat text (vp-entry-text (list "tests/vx_two" '((ret))))) (cat vx_dir vx_file))
	(list
		(list "what has nothing to work out is as it was" (vp-portable place) place)
		(list "a call of a function is what it comes to, inside another too" (vp-portable (list + 1 (list * 2 (list - 5 2)))) 7)
		(list "but not one of a name" (list (vx-throws (list + 1 'fred)) (vx-throws (list 'x (list + 1 :r1)))) '(:t :t))
		(list "what is given is not changed" (str insts) was)
		(list "an entry reads back, worked out" (first (read (string-stream text)))
			(list "tests/vx_one" (list '(label '_0) '(add-cr 42 :r1) '(string "a (b)") (list 'byte place) '(ret)) '(1 "two")))
		(list "a bundle is each by its name" (map (const first) (vp-bundle-read vx_file vx_dir)) '("tests/vx_one" "tests/vx_two"))
		(list "one of it, the text that is translated" (vp-translate-text (second (first (vp-bundle-read vx_file vx_dir)))) (vp-translate-text text))
		(list "as are its instructions with no name" (emit-translate '((add-cr 42 :r1) (ret))) (vp-translate-text "(\qx\q\n((add-cr 42 :r1)\n(ret)))"))
		(list "one that can not be is an error with its name"
			(if (catch (progn (vp-translate-text "(\qtests/vx_bad\q\n((jmp _9)))") :nil) (found? (str %0) "tests/vx_bad")) :t) :t)))))
(pii-remove (cat vx_dir vx_file))
(each (lambda ((name got want)) (assert-list-eq name want got)) vx_said)
