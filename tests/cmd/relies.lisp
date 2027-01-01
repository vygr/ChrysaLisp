(import "service/lock/app.inc")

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
	(regs-in (regs-bits '(:r14 :r0 :r5))) '(:r0 :r5 :r14))

(defq re_lf "\n")
;(relies), where a function goes by more than is declared of what it calls:
;a function made up, as an assembled one is left. It calls :sys_mem :alloc,
;which takes :r0, gives :r0 and :r1 and is declared to trash :r0 to :r2,
;and then reads :r1, which it was given, :r2, which it was not, and :r3,
;which is not trashed
(defq re_probe "obj/vp/tests/scratch_relies_probe")
(with-write-lock ("obj/vp/" (const (* 600 +second))) (save (cat "(\qtests/scratch_relies_probe\q" re_lf "((label '_0)" re_lf "(long -1)" re_lf "(short _9 _1 _6 _8 4096)" re_lf
		"(label '_1)" re_lf "(cpy-cr 8 :r0)" re_lf "(cpy-cr 5 :r2)" re_lf "(cpy-cr 6 :r3)" re_lf
		"(call-p _7)" re_lf "(add-rr :r1 :r0)" re_lf "(add-rr :r2 :r0)" re_lf "(add-rr :r3 :r0)" re_lf
		"(xor-rr :r4 :r4)" re_lf "(ret)" re_lf
		"(label '_6)" re_lf "(label '_7)" re_lf "(long (- _8 *pc*))" re_lf
		"(label '_8)" re_lf "(string \qsys/mem/alloc\q)" re_lf "(byte 0)" re_lf "(label '_9))" re_lf ")" re_lf) re_probe))
(defq re_out (list))
(defun re-said (name ok)
	;the classes are read under a lock, which another test may hold too long:
	;then the check is skipped, said so, not passed. If it is not said, what
	;was said is what the failure shows: it failed the once on the Pi, in a
	;run of every test, and what it said was not kept
	(if (found? (join re_out "") "The classes could not be read")
		(test-skip name "the classes could not be read")
		(assert-eq name "said" (if ok "said" (cat "not said: " (join re_out " | "))))))
(pipe-run "relies -v tests/scratch_relies_probe" (# (push re_out %0)))
(re-said "relies: a register read after a call declared to trash it and not give it is said; not one it gives, one it leaves, nor one made 0 by itself"
	(found? (join re_out "") "tests/scratch_relies_probe (4): after sys/mem/alloc, :r2"))
(with-write-lock ("obj/vp/" (const (* 600 +second))) (pii-remove re_probe))
;(relies -s), the other way round: a register put by round a call that
;leaves it. A function made up that pushes :r1 and :r3 round :sys_mem
;:alloc, which trashes :r0 to :r2 and gives :r0 and :r1: :r3 is put by
;for nothing, :r1 is not
(defq re_probe "obj/vp/tests/scratch_saves_probe")
(with-write-lock ("obj/vp/" (const (* 600 +second))) (save (cat "(\qtests/scratch_saves_probe\q" re_lf "((label '_0)" re_lf "(long -1)" re_lf "(short _9 _1 _6 _8 4096)" re_lf
		"(label '_1)" re_lf "(cpy-cr 8 :r0)" re_lf "(push :r1 :r3)" re_lf
		"(call-p _7)" re_lf "(pop :r1 :r3)" re_lf "(add-rr :r3 :r0)" re_lf "(ret)" re_lf
		"(label '_6)" re_lf "(label '_7)" re_lf "(long (- _8 *pc*))" re_lf
		"(label '_8)" re_lf "(string \qsys/mem/alloc\q)" re_lf "(byte 0)" re_lf "(label '_9))" re_lf ")" re_lf) re_probe))
(setq re_out (list))
(pipe-run "relies -s -q tests/scratch_saves_probe" (# (push re_out %0)))
(re-said "relies -s: a register pushed round a call that leaves it is said, and not one the call gives"
	(and (found? (join re_out "") "round sys/mem/alloc, :r3, put by") (not (found? (join re_out "") ":r1"))))
(with-write-lock ("obj/vp/" (const (* 600 +second))) (pii-remove re_probe))
