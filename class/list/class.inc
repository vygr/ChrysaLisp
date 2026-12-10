(include "././array/class.inc")
(include "./struct.inc")

(def-class :list :array
	(dec-method :vtable class/list/vtable)
	(dec-method :type class/list/type :override)
	(dec-method :create class/list/create)
	(dec-method :copy class/list/copy :static (:r0) (:r0 :r1))
	(dec-method :min_length class/list/min_length :static (:r0) (:r0 :r1))
	(dec-method :ref_all class/list/ref_all :static (:r0) (:r0))
	(dec-method :collect class/list/collect :static (:r0 :r1 :r2) (:r0))
	(dec-method :vcreate class/list/create :override)
	(dec-method :get_raw class/seq/get_raw :final)
	(dec-method :deinit class/list/deinit :override)
	(dec-method :ref_elem class/list/ref_elem :final)
	(dec-method :cat class/list/cat :final)
	(dec-method :slice class/list/slice :final)
	(dec-method :clear class/list/clear :final)
	(dec-method :truncate class/list/truncate :final)
	(dec-method :ref_back class/list/ref_back :final)
	(dec-method :set_elem class/list/set_elem :final)
	(dec-method :append class/list/append :final)
	(dec-method :push class/list/push :static (:r0 :r1) (:r0))
	(dec-method :print class/list/print :final)
	(dec-method :print_enter class/list/print_enter :static (:r0 :r1) (:r0 :r1))
	(dec-method :print_leave class/list/print_leave :static (:r0 :r1) (:r0))
	(dec-method :find class/list/find :final)
	(dec-method :rfind class/list/rfind :final)
	(dec-method :erase class/list/erase :final)
	(dec-method :erase2 class/list/erase2 :final)
	(dec-method :fill class/list/fill :final)
	(dec-method :splice class/list/splice :final)
	(dec-method :lisp_list class/list/lisp_list :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_merge class/list/lisp_merge :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_pivot class/list/lisp_pivot :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_sort class/list/lisp_sort :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_match class/list/lisp_match :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_copy class/list/lisp_copy :static (:r0 :r1) (:r0 :r1)))

;;;;;;;;;;;;;;;;;;;
; parameter helpers
;;;;;;;;;;;;;;;;;;;

(defun list-cast-args (src types &optional dst)
	;inputs
	;(reg ...)
	;'({:num :str :char ...} ...)
	;outputs
	;cast register list
	(assign (map (# (case %1
					((:num :fixed :double) (list %0 +num_value))
					(:str (list '& %0 +str_data))
					(:char (list %0 +str_data 'ub))
					(:t %0))) src types) (ifn dst src)))

(defun list-bind-args (lst src types &optional dst)
	;inputs
	;list object
	; (reg ...)
	;'({:num :str :char &} ...)
	;outputs
	;load and cast register list from list
	;& an argument passed over, as in a (bind), it has no register
	;a register that is not to be loaded is not in the list
	(if (find '&& types) (throw "A register not loaded is left out of the list, there is no && !" types))
	(setd dst src)
	;where each argument that is wanted is
	(bind '(types index)
		(reduce! (# (unless (eql %1 '&)
					(push (first %0) %1)
					(push (second %0) (* (!) +ptr_size)))
				%0) (list types) (lists 2)))
	;test for mismatch
	(unless (apply (const =) (map (const length) (list src dst types)))
		(throw "Mismatched bind specs !" (list src dst types)))
	;load from args list
	(defq i (last src))
	(assign `((,lst +array_begin)) `(,i))
	(assign (map (# (list i %0)) index) src)
	;cast to destination
	(list-cast-args src types dst))

;;;;;;;;;;;;;;;;
; inline methods
;;;;;;;;;;;;;;;;

(defun class/list/cat ()
	;inputs
	;:r0 = list object (ptr)
	;:r1 = list of list objects (ptr)
	;outputs
	;:r0 = new list object (ptr)
	;trashes
	;:r0-:r14, :d0-:d15
	(s-call :list :cat '(:r0 :r1) '(:r0))
	(call :list :ref_all '(:r0) '(:r0)))

(defun class/list/splice ()
	;inputs
	;:r0 = src1 list object (ptr)
	;:r1 = src2 list object (ptr)
	;:r2 = nums object (ptr)
	;outputs
	;:r0 = splice list object (ptr)
	;trashes
	;:r0-:r14, :d0-:d15
	(s-call :list :splice '(:r0 :r1 :r2) '(:r0))
	(call :list :ref_all '(:r0) '(:r0)))

(defun class/list/slice ()
	;inputs
	;:r0 = list object (ptr)
	;:r1 = element start index (uint)
	;:r2 = element end index (uint)
	;outputs
	;:r0 = slice list object (ptr)
	;trashes
	;:r0-:r14, :d0-:d15
	(s-call :list :slice '(:r0 :r1 :r2) '(:r0))
	(call :list :ref_all '(:r0) '(:r0)))
