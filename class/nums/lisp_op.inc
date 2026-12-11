;;;;;;;;;;;;;;;;;;;;;
; vector op bindings
;;;;;;;;;;;;;;;;;;;;;

;the body of the Lisp binding of a vector op, used by a class's lisp.vp,
;which includes class/lisp/class.inc for the :lisp calls it makes

(defun nums-lisp-op (cls op srcs usage)
	;the body of the binding of a vector op of srcs sources, 1 or 2,
	;(op src ... [dst]): every arg of the class cls or under it, the rest
	;the first's class exactly, none shorter than the first, which is not
	;empty; dst made the first's length if not given. The op is taken from
	;the first only once the args are checked. Of the ops of two sources
	;one may fail, a nought divisor: its dst is let go, and an error
	(vp-rdef (dst iter_begin src1 src2 this args argc len1 len2)
		'(:r0 :r1 :r7 :r8 :r10 :r11 :r12 :r13 :r14))
	(defq name (sym (cat :lisp_ (rest op))))
	(entry cls name `(,this ,args))
	(assign `((,args +array_length)) `(,argc))
	(gotoif `(,argc > ,(inc srcs)) 'error)
	(call :lisp :env_args_match `(,args (@ ,(f-path cls :vtable)) ,srcs) '(& tmp))
	(gotoif `(,tmp = 0) 'error)
	(assign `((,args +array_begin)) `(,iter_begin))
	(array-get-args iter_begin (slice (list src1 src2) 0 srcs))
	(assign `((,src1 +array_length)) `(,len1))
	(gotoif `(,len1 = 0) 'error)
	(when (= srcs 2)
		(assign `((,src2 +array_length)) `(,len2))
		(gotoif `(,len1 > ,len2) 'error))
	(vpif `(,argc = ,srcs))
		(v-call :nums :vcreate `(,dst) `(,dst) src1 iter_begin)
		(call :nums :set_cap `(,dst ,len1) `(,dst) :r2)
		(call :nums :set_length `(,dst ,len1) `(,dst &))
	(else)
		(vp-load-rcr iter_begin (* +ptr_size srcs) dst)
		(assign `((,dst +array_length)) `(,len2))
		(gotoif `(,len1 > ,len2) 'error)
		(call :obj :ref `(,dst) `(,dst))
	(endif)
	(cond
		((= srcs 2)
			(v-call cls op `(,dst ,src1 ,src2) `(,dst ,iter_begin) src1)
			(gotoif `(,iter_begin = 0) 'error1))
		(:t (v-call cls op `(,dst ,src1) `(,dst) src1)))
	(exit cls name `(,this ,dst))
	(vp-ret)
(vp-label 'error1)
	(vp-push this args)
	(call :obj :deref `(,dst))
	(vp-pop this args)
(vp-label 'error)
	(assign `(,this) '(:r0))
	(jump :lisp :repl_error `(,args ,usage +error_msg_wrong_types)))
