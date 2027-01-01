(import "service/lock/app.inc")

(report-header "trace: which registers a function trashes, and what each instruction may be given")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "cmd/trace.lisp")

(defun tr-args (op)
	; (tr-args op) -> :nil | args
	;args for an op that says what it takes in its name, a letter for each,
	;r a register, d and f a float's, c a constant and p a label
	(defq letters (second (split op "-")))
	(and letters (notany (# (starts-with %0 op)) '("call" "jmp")) (every (# (find %0 "rcdfp")) letters)
		(cat (map (# (case %0 ("r" :r1) ("d" :d1) ("f" :f1) ("c" 8) (:t 'a_label))) letters)
			(if (starts-with "b" op) '(a_label) '()))))

(assert-list-eq "every op there is has what it takes" '() (filter (# (not (. +inst_specs :find %0))) +vp_emit_ops))
(assert-list-eq "and it is what the name of the op says" '()
	(filter (lambda (op)
			(and (defq args (tr-args op))
				(or (/= (length args) (length (defq spec (. +inst_specs :find op))))
					(notevery (const check-op-type) spec args))))
		+vp_emit_ops))
(assert-list-eq "a register of another kind is not it" '(:nil :nil :nil :nil :nil)
	(map (# (if (check-op-type %0 %1) :t)) '(:r :d :f :c :label) '(:d1 :f1 :d1 :r1 :r1)))

(test-cases
	(format-trashes '(:r2 :r0 :r1 :r9 :d15 :d14)) ":r0-:r2, :r9, :d14-:d15"
	(format-trashes '(:rsp)) "none"
	;as each function begins, every register has what it had
	(format-trashes (vpmap)) "none"
	(format-trashes (vpmap-clobber (vpmap) '(:r3 :d0))) ":r3, :d0")

;functions made up, as a build leaves them, in a folder of this run's own
(defq tr_dir (cat "tests/scratch/test_trace_" (str (pii-pid)) "/") tr_file (cat tr_dir "made")
	*vp_root* tr_dir opt_v 0 opt_i :nil)

(defun tr-function (name callee &rest insts)
	; (tr-function name callee inst ...) -> str
	;a function of a bundle, (call-p _7) in it a call of callee
	(cat "(\q" name "\q\n((label '_0)\n(long -1)\n(short _9 _1 _6 _8 4096)\n(label '_1)\n"
		(join (map (const str) insts) "\n")
		"\n(label '_6)\n(label '_7)\n(long (- _8 *pc*))\n(label '_8)\n(string \q" callee "\q)\n(byte 0)\n(label '_9))\n)\n"))

(with-write-lock ("obj/vp/" (const (* 600 +second))) (save (cat
		(tr-function "tr/leaf" "none" '(cpy-cr 1 :r3) '(add-rr :r3 :r0) '(ret))
		;a register put by and brought back is as it was, one moved and moved
		;back is too, and a single is the double it is of
		(tr-function "tr/saves" "tr/leaf" '(push :r3 :r4) '(call-p _7) '(cpy-cr 0 :r4) '(pop :r3 :r4) '(ret))
		(tr-function "tr/moves" "none" '(cpy-rr :r5 :r6) '(cpy-cr 0 :r5) '(cpy-rr :r6 :r5) '(cvt-df :d2 :f7) '(ret))
		;what is done on one way through is done
		(tr-function "tr/ways" "tr/leaf" '(beq-cr 0 :r1 _2) '(call-p _7) '(label (quote _2)) '(ret))
		;two pushes may be taken back by one free
		(tr-function "tr/leaves" "none" '(push :r1 :r3) '(free 16) '(alloc 16) '(free 8) '(ret))) tr_file))
(defq tr_db (propagate-trashes '("tr/leaf" "tr/saves" "tr/moves" "tr/ways" "tr/leaves")))
(assert-list-eq "what each function trashes, by what it does and what it calls"
	'(":r0, :r3" ":r0" ":r6, :d7" ":r0, :r3" "none")
	(map (# (format-trashes (second (. tr_db :find %0)))) '("tr/leaf" "tr/saves" "tr/moves" "tr/ways" "tr/leaves")))
(assert-list-eq "and the stack one of them does not give back" '(:nil :nil "leaves with 8 still on the stack")
	(map (# (. *stack_said* :find %0)) '("tr/saves" "tr/ways" "tr/leaves")))

(with-write-lock ("obj/vp/" (const (* 600 +second))) (pii-remove tr_file))
(pii-remove tr_dir)

;(trace -i), the registers of each op: a single's op names singles, :fN,
;a double's doubles, :dN, and a convert of one to the other one of each,
;as the assembler gave them. A function made up of three of them not so
;and one so
(defq tr_lf "\n" tr_out (list))
(defq tr_probe "obj/vp/tests/scratch_width_probe")
(with-write-lock ("obj/vp/" (const (* 600 +second))) (save (cat "(\qtests/scratch_width_probe\q" tr_lf "((label '_0)" tr_lf "(long -1)" tr_lf "(short _9 _1 _6 _8 4096)" tr_lf
		"(label '_1)" tr_lf "(add-dd :f1 :d0)" tr_lf "(mul-ff :f1 :d0)" tr_lf "(cvt-fd :d1 :d0)" tr_lf
		"(cvt-fd :f1 :d0)" tr_lf "(ret)" tr_lf
		"(label '_6)" tr_lf "(label '_7)" tr_lf "(label '_8)" tr_lf "(label '_9))" tr_lf ")" tr_lf) tr_probe))
(pipe-run "trace -i tests/scratch_width_probe" (# (push tr_out %0)))
(assert-list-eq "trace -i: a single's register to a double's op, a double's to a single's, and a convert's of the wrong width are said, not the right one"
	'(3 :nil)
	(progn (defq tr_lines (split (join tr_out "") "\n"))
		(list (reduce (# (if (found? %1 "INTEGRITY ERROR") (inc %0) %0)) tr_lines 0)
			(some (# (found? %0 "(cvt-fd :f1 :d0)")) tr_lines))))
(with-write-lock ("obj/vp/" (const (* 600 +second))) (pii-remove tr_probe))
