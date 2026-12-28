;;;;;;;;;;;;;;;;;;
; class definition
;;;;;;;;;;;;;;;;;;

;what is kept of a method, a list, as (method-lookup) has it: the path of its
;function, :static, :virtual or :final, the registers it takes and those it
;gives, and where it is in the vtable, which a static method does not have
(enums +method 0
	(enum path type in out slot))

;module
(env-push)

(defcvar '*vtables* (pmap) '*supers* (pmap))

;;;;;;;;;;;;;;;
; class calling
;;;;;;;;;;;;;;;

(defun method-lookup (%0 %1)
	;%0 = class name
	;%1 = member name
	(or (pfind (pfind *vtables* %0) %1)
		(throw "No such method !" (list %0 %1))))

(defun method-input (%0 %1 &optional %2)
	;%0 = class name
	;%1 = member name
	;%2 = input parameter index, :nil for entire list
	(defq %0 (elem-get (method-lookup %0 %1) +method_in))
	(if %2 (elem-get %0 %2) %0))

(defun method-output (%0 %1 &optional %2)
	;%0 = class name
	;%1 = member name
	;%2 = output parameter index, :nil for entire list
	(defq %0 (elem-get (method-lookup %0 %1) +method_out))
	(if %2 (elem-get %0 %2) %0))

(defun trash-regs (%0)
	;%0 = what a method is declared to trash, (:r1-:r14 :d0)
	;the registers that is, each by itself: a range is from the first of
	;it to the last, of the one kind. A single and its double are one
	;register, a trash of either is of both: :f3 is the register :d3
	(reduce (lambda (out reg)
			(defq ends (split (str reg) "-") kind (slice (first ends) 0 2)
				kind (if (eql kind ":f") ":d" kind)
				from (str-to-num (slice (first ends) 2 -1)) to (str-to-num (slice (last ends) 2 -1)))
			(each! (# (push out (sym (cat kind (str (!)))))) '() from (inc to))
			out) %0 (list)))

(defun f-path (%0 %1)
	;%0 = class name
	;%1 = slot method name
	(elem-get (method-lookup %0 %1) +method_path))

(defun s-path (%0 %1)
	;%0 = class name
	;%1 = slot method name
	(elem-get (method-lookup (pfind *supers* %0) %1) +method_path))

(defun f-entry (%0 %1 %2)
	;%0 = class name
	;%1 = slot method name
	;%2 = in parameters
	(assign (elem-get (method-lookup %0 %1) +method_in) %2))

(defun f-exit (%0 %1 %2)
	;%0 = class name
	;%1 = slot method name
	;%2 = out parameters
	(assign %2 (elem-get (method-lookup %0 %1) +method_out)))

(defun l-entry (%0)
	;%0 = in parameters
	(cond
		((not %0))
		((assign (slice +vp_rregs_0_14 0 (length %0)) %0))))

(defun l-exit (%0)
	;%0 = out parameters
	(cond
		((not %0))
		((assign %0 (slice +vp_rregs_0_14 0 (length %0))))))

;;;;;;;;;;;;;;;;;;
; class definition
;;;;;;;;;;;;;;;;;;

(pinsert *vtables* :nil (pmap :vslot 0))

(defun vtable-emit (class)
	(if (eql (defq _ (pfind *supers* class)) :nil)
		(vp-long 0) (fn-add-link (f-path _ :vtable)))
	(each (lambda ((k v))
			(and (nql :vslot k)
				(find (elem-get v +method_type) '(:virtual :final))
				(fn-add-link (elem-get v +method_path))))
		(partition (pfind *vtables* class) 2)))

(defun override ()
	(elem-set (setq m (cat m)) +method_path mfunc)
	(if regs_in (elem-set m +method_in regs_in))
	(if regs_out (elem-set m +method_out regs_out))
	(pinsert vtable mname m))

(defmacro def-class (class super &rest lines)
	; (def-class class super (dec-method name function [type regs_in regs_out]) ...)
	;what a method trashes is said by its function's trashes comment
	(defq vtable (copy (pfind *vtables* super)))
	(each (lambda ((& mname mfunc &optional mtype regs_in regs_out))
			(setd mtype :static)
			(if (defq m (pfind vtable mname))
				;existing method
				(case mtype
					(:static
						(if (eql (elem-get m +method_type) :static)
							(override)
							(throw "Virtual method already exists !" mname)))
					(:final
						(case (elem-get m +method_type)
							(:virtual
								(override)
								(elem-set m +method_type mtype))
							(:final
								(throw "Virtual method is final !" mname))
							(:t (throw "Static method already exists !" mname))))
					(:override
						(case (elem-get m +method_type)
							(:virtual
								(override))
							(:final
								(throw "Virtual method is final !" mname))
							(:t (throw "Static method already exists !" mname))))
					(:virtual
						(throw "Method already exists !, use override ?" mname))
					(:t (throw "Must use static, virtual, final or override ! " mtype)))
				;new method
				(case mtype
					(:static
						(pinsert vtable mname (list mfunc mtype regs_in regs_out)))
					((:virtual :final)
						(pinsert vtable :vslot (defq _ (num (+ (pfind vtable :vslot) +ptr_size))))
						(pinsert vtable mname (list mfunc mtype regs_in regs_out _)))
					(:override
						(throw "Method does not exist !" mname))
					(:t (throw "Must use static, virtual, final or override ! " mtype)))))
		lines)
	`(progn (pinsert *vtables* ',class ',vtable) (pinsert *supers* ',class ',super)))

(defmacro def-method (class member)
	`(def-func (f-path ,class ,member)))

;;;;;;;;;;;;;;;;;;
; function helpers
;;;;;;;;;;;;;;;;;;

(defun call (%0 &optional %1 %2 %3 %4)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = out parameters
	;%4 = dispatch reg
	(cond
		((and %1 (sym? %1) (nql %1 :nil))
			(cond
				;f-call
				((eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
					(assign %2 (elem-get m +method_in))
					(fn-call (elem-get m +method_path)))
				;v-call
				(:t (if (find (setd %4 :r14) (defq _ (elem-get m +method_in)))
						(throw "Dispatch register conflicts with arg !" (list %4 _)))
					(assign %2 _)
					(vp-load-rcr (first _) +obj_vtable %4)
					(vp-call-rc %4 (elem-get m +method_slot) %0 %1)))
			(if %3 (assign (elem-get m +method_out) %3)))
		(:t ;l-call
			(cond
				((not %1))
				((assign %1 (slice +vp_rregs_0_14 0 (length %1)))))
			(vp-call %0)
			(cond
				((not %2))
				((assign (slice +vp_rregs_0_14 0 (length %2)) %2))))))

(defun jump (%0 %1 &optional %2 %3)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = dispatch reg
	(cond
		((eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
			(assign %2 (elem-get m +method_in))
			(fn-jump (elem-get m +method_path)))
		(:t (if (find (setd %3 :r14) (defq _ (elem-get m +method_in)))
				(throw "Dispatch register conflicts with arg !" (list %3 _)))
			(assign %2 _)
			(vp-load-rcr (first _) +obj_vtable %3)
			(vp-jmp-rc %3 (elem-get m +method_slot) %0 %1))))

(defmacro entry (&rest %0)
	;either
	;%0 = class name
	;%1 = slot method name
	;%2 = in parameters
	;or
	;%0 = in parameters
	(cat (if (= (length %0) 1) '(l-entry) '(f-entry)) %0))

(defmacro exit (&rest %0)
	;either
	;%0 = class name
	;%1 = slot method name
	;%2 = out parameters
	;or
	;%0 = out parameters
	(cat (if (= (length %0) 1) '(l-exit) '(f-exit)) %0))

;;;;;;;;;;;;;;;;
; method calling
;;;;;;;;;;;;;;;;

(defun f-call (%0 %1 &optional %2 %3)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = out parameters
	(unless (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is not static ! Use v-call ?" (list %0 %1)))
	(assign %2 (elem-get m +method_in))
	(fn-call (elem-get m +method_path))
	(if %3 (assign (elem-get m +method_out) %3)))

(defun f-jmp (%0 %1 &optional %2)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	(unless (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is not static ! Use v-jump ?" (list %0 %1)))
	(assign %2 (elem-get m +method_in))
	(fn-jump (elem-get m +method_path)))

(defun f-bind (%0 %1 %2)
	;%0 = class name
	;%1 = member name
	;%2 = reg
	(unless (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is not static ! Use v-bind ?" (list %0 %1)))
	(fn-bind (elem-get m +method_path) %2))

(defun s-call (%0 %1 &optional %2 %3)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = out parameters
	(if (eql (elem-get (defq m (method-lookup (pfind *supers* %0) %1)) +method_type) :static)
		(unless (eql %1 :init)
			(throw "Method is static !" (list (pfind *supers* %0) %1))))
	(assign %2 (elem-get m +method_in))
	(unless (eql (elem-get m +method_path) 'class/obj/null)
		(fn-call (elem-get m +method_path))
		(if %3 (assign (elem-get m +method_out) %3))))

(defun s-jump (%0 %1 &optional %2)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	(if (eql (elem-get (defq m (method-lookup (pfind *supers* %0) %1)) +method_type) :static)
		(unless (eql %1 :init)
			(throw "Method is static !" (list (pfind *supers* %0) %1))))
	(assign %2 (elem-get m +method_in))
	(if (eql (elem-get m +method_path) 'class/obj/null)
		(vp-ret)
		(fn-jump (elem-get m +method_path))))

(defun s-bind (%0 %1 %2)
	;%0 = class name
	;%1 = member name
	;%2 = reg
	(defq m (method-lookup (pfind *supers* %0) %1))
	(if (eql (elem-get m +method_type) :static)
		(throw "Method is static !" (list (pfind *supers* %0) %1)))
	(fn-bind (elem-get m +method_path) %2))

(defun v-call (%0 %1 &optional %2 %3 %4 %5)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = out parameters
	;%4 = obj reg
	;%5 = dispatch reg
	(if (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is static ! Use f-call ?" (list %0 %1)))
	(if (find (setd %4 :r0 %5 :r14) (defq _ (elem-get m +method_in)))
		(throw "Dispatch register conflicts with arg !" (list %5 _)))
	(assign %2 _)
	(vp-load-rcr %4 +obj_vtable %5)
	(vp-call-rc %5 (elem-get m +method_slot) %0 %1)
	(if %3 (assign (elem-get m +method_out) %3)))

(defun v-jump (%0 %1 &optional %2 %3 %4)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = obj reg
	;%4 = dispatch reg
	(if (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is static ! Use f-jmp ?" (list %0 %1)))
	(if (find (setd %3 :r0 %4 :r14) (defq _ (elem-get m +method_in)))
		(throw "Dispatch register conflicts with arg !" (list %4 _)))
	(assign %2 _)
	(vp-load-rcr %3 +obj_vtable %4)
	(vp-jmp-rc %4 (elem-get m +method_slot) %0 %1))

(defun v-bind (%0 %1 &optional %2 %3)
	;%0 = class name
	;%1 = member name
	;%2 = obj reg
	;%3 = dispatch reg
	(setd %2 :r0 %3 :r14)
	(if (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is static ! Use f-bind ?" (list %0 %1)))
	(vp-load-rcr %2 +obj_vtable %3)
	(vp-load-rcr %3 (elem-get m +method_slot) %3))

(defun d-call (%0 %1 &optional %2 %3)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = out parameters
	(if (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is static ! Use f-call ?" (list %0 %1)))
	(assign %2 (elem-get m +method_in))
	(fn-call (elem-get m +method_path))
	(if %3 (assign (elem-get m +method_out) %3)))

(defun d-jump (%0 %1 &optional %2)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	(if (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is static ! Use f-jmp ?" (list %0 %1)))
	(assign %2 (elem-get m +method_in))
	(fn-jump (elem-get m +method_path)))

(defun d-bind (%0 %1 %2)
	;%0 = class name
	;%1 = member name
	;%2 = reg
	(if (eql (elem-get (defq m (method-lookup %0 %1)) +method_type) :static)
		(throw "Method is static ! Use f-bind ?" (list %0 %1)))
	(fn-bind (elem-get m +method_path) %2))

(defun r-call (%0 %1 &optional %2 %3 %4)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = out parameters
	;%4 = dispatch reg
	(defq m (method-lookup %0 %1) _ (elem-get m +method_in))
	(if (find (setd %4 :r14) _)
		(throw "Dispatch register conflicts with arg !" (list %4 _)))
	(assign %2 (cat _ (list %4)))
	(vp-call-r %4 %0 %1)
	(if %3 (assign (elem-get m +method_out) %3)))

(defun r-jump (%0 %1 &optional %2 %3)
	;%0 = class name
	;%1 = member name
	;%2 = in parameters
	;%3 = dispatch reg
	(defq m (method-lookup %0 %1) _ (elem-get m +method_in))
	(if (find (setd %3 :r14) _)
		(throw "Dispatch register conflicts with arg !" (list %3 _)))
	(assign %2 _)
	(vp-jmp-r %3 %0 %1))

(defun l-call (%0 &optional %1 %2)
	;%0 = label
	;%1 = in parameters
	;%2 = out parameters
	(cond
		((not %1))
		((assign %1 (slice +vp_rregs_0_14 0 (length %1)))))
	(vp-call %0)
	(cond
		((not %2))
		((assign (slice +vp_rregs_0_14 0 (length %2)) %2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; generic class construction
;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun signature (%0)
	(vp-align +short_size)
(vp-label 'sig)
	(each (lambda (s)
			(defq cls (sym (to-lower s))
				target (label-sym (link-sym (fn-find-link (f-path cls :vtable)))))
			(vp-short (if (nql s cls) `(- *pc* ,target) `(- ,target *pc*)))) %0))

(defun gen-vtable (%0)
	;%0 = class name
	(def-func (f-path %0 :vtable))
		(vtable-emit %0)
	(def-func-end))

(defun gen-create (%0 &optional %1)
	;%0 = class name
	;%1 = create/init name
	(defq m (method-lookup %0 (if %1 (sym (cat :create_ %1)) :create)) %2 (ifn (elem-get m +method_in) '())
		%3 (slice '(:r14 :r3 :r4 :r5 :r6 :r7 :r8 :r9 :r10 :r11 :r12 :r13) 0 (length %2)))
	(def-func (f-path %0 (if %1 (sym (cat :create_ %1)) :create)))
		;inputs
		;...
		;outputs
		;:r0 = object (ptr), or 0 if its init may fail and did
		;trashes
		;...
		(assign %2 %3)
		;never 0, an alloc stops the task first
		(call :sys_mem :alloc `(,(sym (cat "+" (rest %0) "_size"))) '(:r0 &))
		;init the object, an init that may fail says so by a :r1 out, 0 if
		;it did, and the object is let go
		(defq %4 (if %1 (sym (cat :init_ %1)) :init))
		(cond
			((find :r1 (method-output %0 %4))
				(call %0 %4 `(:r0 (@ ,(f-path %0 :vtable)) ~%3) '(:r0 :r1))
				(vpif '(:r1 = 0))
					;error with init
					(call :sys_mem :free '(:r0))
					(vp-xor-rr :r0 :r0)
				(endif))
			((call %0 %4 `(:r0 (@ ,(f-path %0 :vtable)) ~%3) '(:r0))))
		(vp-ret)
	(def-func-end))

(defun gen-type (%0)
	(def-func (f-path %0 :type))
		;inputs
		;:r0 = ... object (ptr)
		;outputs
		;:r0 = ... object (ptr)
		;:r1 = type list object (ptr)
		;trashes
		;:r1-:r5
		(entry %0 :type '(:r0))
		(vp-push :r0)
		(s-call %0 :type '(:r0) '(& :r0))
		(fn-bind 'sys/statics/statics :r1)
		(assign `((:r1 ,(+ statics_static_syms (eval (sym (cat "static_sym_" (rest %0))))))) '(:r1))
		(class/obj/ref :r1 :r2)
		(call :list :push_back '(:r0 :r1) '(:r1 & & &))
		(vp-pop :r0)
		(exit %0 :type '(:r0 :r1))
		(vp-ret)
	(def-func-end))

;module
(export-symbols
	'(gen-type gen-create gen-vtable def-class def-method
		entry exit call jump s-call d-call s-jump
		v-call v-jump d-jump r-call r-jump v-bind
		f-entry f-exit l-entry l-exit f-path f-bind
		method-input method-output method-lookup trash-regs signature))
(env-pop)
