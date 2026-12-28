(report-header "A function read back: where control goes from each instruction, and what a call in it does")
(import "lib/asm/assembled.inc")
(import "lib/collections/collections.inc")

(assert-list-eq "registers as a comment writes them, the general ones" '(1 2 3 14) (regs-of ":r1-:r3, :r14, :d0-:d15"))
(assert-list-eq "and of none" '() (regs-of "none"))
(assert-list-eq "a register as a bit, 0 if it is not a general one" '(1 0x4000 0 0) (map (const bit-of) '(:r0 :r14 :d1 fred)))
(assert-eq "a list of them, by name or number, each the once" 0x4005 (regs-bits '(:r0 2 :r14 :r0)))
(assert-list-eq "a bundle of a validate build is of its own folder" '("obj/vp/" "obj/vp_validate/" "obj/vp/")
	(map (const vp-root) '(("sys/mem/alloc") ("sys/mem/alloc" "obj/vp_validate/sys/mem/class.vp") ())))

;a function as a bundle has it, in a folder of this test's own
(defq vj_root (cat "tests/scratch/vj_" (str (pii-pid)) "/") vj_file (cat vj_root "one.vp") *vp_root* vj_root)
(save {("vj/one"
((label '_0) (long -1) (short _5 _1 _3 _4 1024) (string "vj/one") (label '_1)
(beq-cr 0 :r1 _2) (call-p _3) (jmp-p _6) (label '_2) (call-rc :r14 24 :vj_b :go) (jmp _1) (ret)
(label '_3) (long (- _4 *pc*)) (label '_6) (long (- _7 *pc*)) (label '_4) (string "vj/two") (label '_7) (string "vj/none") (label '_5)))
("vj/two"
((label '_0)))
} vj_file)
(assert-list-eq "each function by its name, or by its bundle" '(("vj/one" "vj/two") ("vj/one" "vj/two") ("vj/two"))
	(map (const vp-functions-of) (list '() (list vj_file) '("vj/two"))))
(bind '(vj_insts vj_labels vj_start vj_all) (insts-of "vj/one"))
(assert-list-eq "from where it is entered to its links" '(label beq-cr call-p jmp-p label call-rc jmp ret) (map (const first) vj_insts))
(assert-eq "where that is" 4 vj_start)
(assert-list-eq "none of one there is not, or that has no header" '(:nil :nil) (list (insts-of "vj/three") (insts-of "vj/two")))
(each (const pii-remove) (list vj_file (slice vj_root 0 -2)))

(assert-list-eq "on to the next, a branch or to its label, a jump to it only, and nowhere from what leaves"
	'((1) (2 4) (3) () (5) (6) (0) ()) (next-of vj_insts vj_labels vj_start))
(assert-list-eq "a label not in the function is no place in it" '(4 :nil :nil)
	(map (# (target-of %0 vj_labels vj_start (length vj_insts))) '((jmp _2) (jmp _5) (jmp-r :r1))))

;the classes as (files-classes-info) has them, :vj_b over :vj_a
(defun vj-method (kind function trashes &optional takes gives)
	(scatter (Emap) :type kind :function function :trashes trashes :dec_line 1
		:dec_inputs (ifn takes "none") :dec_outputs (ifn gives "none") :inputs "none" :outputs "none"))
(defq vj_db (scatter (Emap)
	:vj_a (scatter (Emap) :parent :nil :subclasses '(:vj_b) :methods (scatter (Emap)
			:go (vj-method :virtual "vj/a_go" ":r1-:r2" ":r0" ":r0, :r1")
			:make (vj-method :static "vj/two" ":r0-:r3" ":r1" ":r0")))
	:vj_b (scatter (Emap) :parent :vj_a :subclasses '() :methods (scatter (Emap)
			:go (vj-method :override "vj/b_go" ":r3")
			:create (vj-method :static "vj/b_create" "none")
			:remake (vj-method :static "vj/two" ":r5" ":r1-:r2" ":r2"))))
	vj_methods (methods-of vj_db))
(assert-list-eq "what is not said again is as the class under it says" '(1 3)
	(map (# (declared-of vj_db :vj_b :go %0)) '(:dec_inputs :dec_outputs)))
(assert-list-eq "a create that says nothing gives the object" '(0 1) (map (# (declared-of vj_db :vj_b :create %0)) '(:dec_inputs :dec_outputs)))
(defun vj-called (i) (called-of (elem-get vj_insts i) vj_all vj_labels vj_methods))
(assert-list-eq "one function that is two methods: all either trashes and gives, and takes only what both do"
	(list "vj/two" (+ 15 (<< 1 5)) 2 5) (vj-called 2))
(assert-eq "nothing is known of one no class has" :nil (vj-called 3))
(assert-list-eq "through a vtable it may be any over it, and the register it is by goes" (list (+ 8 (<< 1 14)) 1 3) (rest (vj-called 5)))
(assert-eq "nor of what is no call" :nil (vj-called 6))
