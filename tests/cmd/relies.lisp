(report-header "relies: what each instruction reads and writes of the registers")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "cmd/relies.lisp")
(import "lib/asm/ops.inc")

(defun re-inst (op)
	; (re-inst op) -> :nil | inst
	;an instruction of an op that says what it takes in its name, a letter
	;for each, r a register, d and f a float's, c a constant and p a label
	(defq r -1 letters (second (split op "-")))
	(and letters (notany (# (starts-with %0 op)) '("call" "jmp")) (every (# (find %0 "rcdfp")) letters)
		(cat (list op) (map (# (case %0
						("r" (elem-get +regs (++ r)))
						("d" :d1)
						("f" :f1)
						("c" 8)
						(:t 'a_label))) letters)
			(if (starts-with "b" op) '(a_label) '()))))

(defun re-flow (inst)
	; (re-flow inst) -> (reads writes)
	;by the kind of thing it is, docs/vm/vp_vm.md: the last is what is
	;written, and read as well by what works on it
	(defq kind (first (split (first inst) "-")) regs (reduce! (# (logior %0 (bit-of %1))) (list inst) 0 1) last_reg (bit-of (last inst)))
	(cond
		((or (eql kind "store") (starts-with "b" kind)) (list regs 0))
		((eql kind "swp") (list regs regs))
		((find kind '("load" "lea" "cpy" "cvt" "abs")) (list (logand regs (lognot last_reg)) last_reg))
		((list regs last_reg))))

(defq re_insts (filter (const identity) (map (const re-inst) +vp_emit_ops)))
(assert-true "most of the ops say what they take" (> (length re_insts) 100))
(assert-list-eq "what each of them reads and writes" '()
	(filter (# (nql (str (re-flow %0)) (str (flow-of %0)))) re_insts))

(test-cases
	;made 0 by itself, nothing is read
	(flow-of '(xor-rr :r3 :r3)) (list 0 (bit-of :r3))
	(flow-of '(sub-rr :r3 :r3)) (list 0 (bit-of :r3))
	(flow-of '(and-rr :r3 :r3)) (list (bit-of :r3) (bit-of :r3))
	(flow-of '(push :r1 :r14)) (list (regs-bits '(:r1 :r14)) 0)
	(flow-of '(pop :r1 :r14)) (list 0 (regs-bits '(:r1 :r14)))
	(flow-of '(ret)) '(0 0)
	(regs-in (regs-bits '(:r14 :r0 :r5))) '(:r0 :r5 :r14)
	(regs-in 0) '())
