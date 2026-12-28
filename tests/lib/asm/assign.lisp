(report-header "Assign: the instructions a copy of each kind is, none written over before it is read, and what it refuses")

;what each gives, by the assembler whole, as a source file has it, and its
;emit list a new one, for the CPU this node is on
(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
(defq va_said (within-compile-env (lambda ()
	(include "lib/asm/func.inc")
	(defq va_env (def *compile_env* '*func_env* (env)))
	(defun va-emits (src dst) (defq *emit_list* (list)) (assign src dst) *emit_list*)
	(defun va-throws (src dst text) (if (catch (progn (va-emits src dst) :nil) (found? (str %0) text)) :t :nil))
	(defun va-run (code)
		; (va-run code) -> (num ...)
		;what the first four registers hold after copies, each its own number before
		(defq held (list 0 1 2 3))
		(each (lambda ((op s d)) (elem-set held (find d regs) (elem-get held (find s regs)))) code)
		held)
	(defun va-cycle? (from)
		; (va-cycle? from) -> :t | :nil
		;is one of three registers, each to be what from says, needed for itself by way of another
		(some (lambda (s)
				(defq at (!) i s)
				(times 2 (unless (= i at) (if (< i 3) (setq i (elem-get from i)))))
				(and (/= s at) (= i at))) from))
	(defq regs '(:r0 :r1 :r2 :r3) wrong (list) cycles 0)
	;every way three registers may be given of four
	(times 64
		(defq k (!) from (list (% k 4) (% (/ k 4) 4) (/ k 16)) src (map (# (elem-get regs %0)) from) dst '(:r0 :r1 :r2))
		(if (va-cycle? from)
			(progn (++ cycles) (unless (va-throws src dst "Copy cycle detected !") (push wrong from)))
			(unless (eql (str (cat from '(3))) (str (va-run (va-emits src dst)))) (push wrong from))))
	(defq out (list
		(list "from a register" (map (# (va-emits '(:r1) (list %0))) '(:r2 (:r2 8) (:r2 8 i) (:r2 8 ub) (:r2 :r3) (:r2 :r3 s)))
			'(((cpy-rr :r1 :r2)) ((store-rrc :r1 :r2 8)) ((store-rrc-i :r1 :r2 8)) ((store-rrc-b :r1 :r2 8)) ((store-rrr :r1 :r2 :r3)) ((store-rrr-s :r1 :r2 :r3))))
		(list "to a register" (map (# (va-emits (list %0) '(:r1))) '(42 (:r2 8) (:r2 8 i) (:r2 8 ui) (:r2 8 b) (:r2 :r3) (:r2 :r3 us) (& :r2 8) (& :r2 :r3)))
			'(((cpy-cr 42 :r1)) ((load-rcr :r2 8 :r1)) ((load-rcr-i :r2 8 :r1)) ((load-rcr-ui :r2 8 :r1)) ((load-rcr-b :r2 8 :r1)) ((load-rrr :r2 :r3 :r1))
				((load-rrr-us :r2 :r3 :r1)) ((lea-rcr :r2 8 :r1)) ((lea-rrr :r2 :r3 :r1))))
		(list "of a float, by the width its name says" (map (# (va-emits (list (first %0)) (list (second %0))))
				'((:d1 :d2) (:f1 :f2) (:d1 :r2) (:f1 :r2) (:r1 :d2) (:r1 :f2) (:d1 (:r2 8)) (:f1 (:r2 8 i)) ((:r2 8) :d1) ((:r2 8 i) :f1)))
			'(((cpy-dd :d1 :d2)) ((cpy-dd :d1 :d2)) ((cpy-dr :d1 :r2)) ((cpy-fr :f1 :r2)) ((cpy-rd :r1 :d2)) ((cpy-rf :r1 :f2))
				((store-drc :d1 :r2 8)) ((store-frc :f1 :r2 8)) ((load-rcd :r2 8 :d1)) ((load-rcf :r2 8 :f1))))
		(list "nothing for one not wanted or there already" (va-emits '(:r0 :r1 :r2) '(:r0 & :r3)) '((cpy-rr :r2 :r3)))
		(list "nothing of nothing" (va-emits '() '()) '())
		(list "a base is read before it is written" (va-emits '((:r0 0) (:r0 8)) '(:r0 :r1)) '((load-rcr :r0 8 :r1) (load-rcr :r0 0 :r0)))
		(list "and a register a store is by" (va-emits '(:r1 :r2) '(:r2 (:r2 0))) '((store-rrc :r2 :r2 0) (cpy-rr :r1 :r2)))
		(list "a single is its double's register, the double is read before the single is written"
			(va-emits '((:r1 0 i) :d0) '(:f0 :d1)) '((cpy-dd :d0 :d1) (load-rcf :r1 0 :f0)))
		(list "and the single before the double is" (va-emits '((:r1 0) :f0) '(:d0 :f1)) '((cpy-dd :d0 :d1) (load-rcd :r1 0 :d0)))
		(list "and to memory" (va-emits '((:r1 0 i) :d0) '(:f0 (:r2 8))) '((store-drc :d0 :r2 8) (load-rcf :r1 0 :f0)))
		(list "every way three registers may be given of four" wrong '())
		;27 less what goes round of 3 and 2: two threes, and three twos with
		;the third of any of its other 2, itself or :r3, or of one of the two
		(list "of them there are cycles" cycles (+ 2 (* 3 4)))
		(list "a name that is not a register is made one" (progn (va-emits '(:r5) '(fred)) (get 'fred *func_env*)) :r5)))
	(each (lambda ((name src dst text)) (push out (list name (va-throws src dst text) :t))) '(
		("not as many as there are places" (:r0 :r1) (:r2) "Mismatching number")
		("a place skipped by _" (:r0) (_) "skipped is &")
		("two the other way round" (:r0 :r1) (:r1 :r0) "Copy cycle detected !")
		("nor of a double and a single of the same two" (:f0 :d1) (:f1 :d0) "Copy cycle detected !")
		("a single to a double" (:f0) (:d1) "A single and a double")
		("32 bits to a double" ((:r0 0 i)) (:d1) "32 bits to a double")
		("a double to 32 bits" (:d1) ((:r0 0 i)) "A double to 32 bits")
		("memory to memory" ((:r0 0)) ((:r1 0)) "Invalid dst parameter !")
		("a constant to memory" (0) ((:r1 0)) "Invalid dst parameter !")
		("a register there is not" (:r0) (:r15) ":reg equate !")))
	out)))
(each (lambda ((name got want)) (assert-list-eq name want got)) va_said)
