(report-header "Structured code: the branches an if, a loop and a case are, and what is compared by which")

;a function of each, as a source file has them, and what a compile makes
;of it, by the assembler whole: the instructions of its body, a label its
;number, 1 the first
(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
(defq vd_file (cat "tests/scratch/tmp_code_" (str (pii-pid)) ".vp") vd_cases '(
	("an if is a branch past it" "(vpif '(:r1 = 5)) (vp-add-cr 1 :r2) (endif)"
		((bne-cr 5 :r1 1) (add-cr 1 :r2) (label 1)))
	("else is past the rest" "(vpif '(:r1 < :r2)) (vp-add-cr 1 :r2) (else) (vp-add-cr 2 :r2) (endif)"
		((bge-rr :r2 :r1 1) (add-cr 1 :r2) (jmp 2) (label 1) (add-cr 2 :r2) (label 2)))
	("each of its tests must hold" "(vpif '(:r1 > 0) '(:r2 <= 9)) (vp-add-cr 1 :r2) (endif)"
		((ble-cr 0 :r1 1) (bgt-cr 9 :r2 1) (add-cr 1 :r2) (label 1)))
	("elseif is tried if the first was not" "(vpif '(:r1 = 1)) (vp-add-cr 1 :r2) (elseif '(:r1 /= 2)) (vp-add-cr 2 :r2) (endif)"
		((bne-cr 1 :r1 1) (add-cr 1 :r2) (jmp 2) (label 1) (beq-cr 2 :r1 2) (add-cr 2 :r2) (label 2)))
	("a loop goes round while it holds" "(loop-while '(:r1 >= 1)) (vp-sub-cr 1 :r1) (loop-end)"
		((label 1) (blt-cr 1 :r1 2) (sub-cr 1 :r1) (jmp 1) (label 2)))
	("or till it does" "(loop-start) (vp-sub-cr 1 :r1) (loop-until '(:r1 = 0))"
		((label 1) (sub-cr 1 :r1) (bne-cr 0 :r1 1) (label 2)))
	("out of it, on with it, and out of the one round it by its name"
		"(loop-start 'far) (loop-start) (breakif '(:r1 = 1)) (continueif '(:r1 = 2)) (breakifnot '(:r1 = 3) 'far) (loop-end) (loop-end)"
		((label 1) (beq-cr 1 :r1 2) (beq-cr 2 :r1 1) (bne-cr 3 :r1 3) (jmp 1) (label 2) (jmp 1) (label 3)))
	("a case is come to if none before it was it" "(switch) (vpcase '(:r1 = 1)) (vp-add-cr 1 :r2) (break) (default) (vp-add-cr 2 :r2) (endswitch)"
		((label 1) (bne-cr 1 :r1 2) (add-cr 1 :r2) (jmp 3) (label 2) (add-cr 2 :r2) (label 3)))
	("doubles by the 64 bit compares, singles by the 32" "(gotoif '(:d1 < :d2) 'on) (gotoif '(:f1 < :f2) 'on) (vp-label 'on)"
		((blt-dd :d2 :d1 1) (blt-ff :f2 :f1 1) (label 1)))
	;a NaN is neither < nor >=, so a test of reals not held is not the other test held
	("a NaN is let through no if" "(vpif '(:d1 < :d2)) (vp-add-cr 1 :r2) (endif)"
		((blt-dd :d2 :d1 1) (jmp 2) (label 1) (add-cr 1 :r2) (label 2)))))

(defun vd-body (code)
	; (vd-body code) -> (inst ...)
	;what is between a mark put first and the return, each label by its
	;number of the body's own, the two before it are of the header
	(defq at (some (# (if (eql (first %0) 'cpy-cr) (!))) code) end (some (# (if (eql (first %0) 'ret) (!))) code))
	(map! (lambda (inst)
			(defq to (last inst) to (if (list? to) (last to) to) name (str to))
			(if (starts-with "_" name) (push (slice inst 0 -2) (- (str-to-num (rest name)) 2)) inst))
		(list code) (inc at) end))

(defq vd_said (within-compile-env (lambda ()
	(save (apply (const cat) (push (map (# (cat "(def-func 'tests/vd" (str (!)) ") (vp-cpy-cr 0 :r14)\n" (second %0) "\n(vp-ret) (def-func-end)\n")) vd_cases) "")) vd_file)
	(include "lib/asm/func.inc")
	(vp-compile vd_file))))
(pii-remove vd_file)
(assert-eq "all are compiled" (length vd_cases) (length vd_said))
(each (lambda ((name & want) (& code)) (assert-list-eq name want (vd-body code))) vd_cases vd_said)
