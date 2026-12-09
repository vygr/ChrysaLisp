(include "././array/class.inc")
(include "./struct.inc")

(def-class :nums :array
	(dec-method :vtable class/nums/vtable)
	(dec-method :type class/nums/type :override)
	(dec-method :hash class/nums/hash :override)
	(dec-method :vcreate class/nums/create :override)
	(dec-method :add class/nums/add :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :sub class/nums/sub :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :mul class/nums/mul :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :div class/nums/div :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :mod class/nums/mod :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :abs class/nums/abs :virtual (:r0 :r1) (:r0))
	(dec-method :sum class/nums/sum :virtual (:r0) (:r0 :r1))
	(dec-method :scale class/nums/scale :virtual (:r0 :r1 :r2) (:r0))
	(dec-method :min class/nums/min :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :max class/nums/max :virtual (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :dot class/nums/dot :virtual (:r0 :r1) (:r0 :r1))
	(dec-method :add_scaled class/nums/add_scaled :virtual (:r0 :r1 :r2 :r3) (:r0))
	(dec-method :convert class/nums/convert :virtual (:r0 :r1 :r3) (:r0))
	(dec-method :kind class/nums/kind :static (:r0) (:r0 :r1))
	(dec-method :narrow class/nums/narrow :static (:r0 :r1) (:r0))
	(dec-method :create class/nums/create)
	(dec-method :lisp_add class/nums/lisp_add :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_sub class/nums/lisp_sub :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_mul class/nums/lisp_mul :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_div class/nums/lisp_div :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_mod class/nums/lisp_mod :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_sum class/nums/lisp_sum :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_dot class/nums/lisp_dot :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_add_scaled class/nums/lisp_add_scaled :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_convert class/nums/lisp_convert :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_scale class/nums/lisp_scale :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_min class/nums/lisp_min :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_max class/nums/lisp_max :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_abs class/nums/lisp_abs :static (:r0 :r1) (:r0 :r1)))

;;;;;;;;;;;;;;;;;;;;;
; inline vector loops
;;;;;;;;;;;;;;;;;;;;;

(defun nums-loop-until (srcs elms end dst func)
	(loop-start)
		(each (# (assign (list (list %0 0)) (list %1))) srcs elms)
		(each (# (vp-add-cr +long_size %0)) srcs)
		(defq r (apply func elms))
		(when dst
			(assign (list r) (list (list dst 0)))
			(vp-add-cr +long_size dst))
	(loop-until `(,(first srcs) = ,end)))

(defun nums-loop-while (srcs elms end dst func)
	(vpif `(,(first srcs) /= ,end))
		(nums-loop-until srcs elms end dst func)
	(endif))

(defun nums-map (sobs dobs elms sitrs ditrs eitr func &optional fpre fpost)
	(assign `((,(first sobs) +array_length)) `(,eitr))
	(vp-simd vp-load-rcr (cat sobs dobs) (list +array_begin) (cat sitrs ditrs))
	(vp-shl-cr (log2 +ptr_size) eitr)
	(vp-add-rr (first sitrs) eitr)
	(if fpre (fpre))
	(nums-loop-until sitrs elms eitr (first ditrs) func)
	(if fpost (fpost)))

(defun nums-reduce (sobs elms sitrs eitr func &optional fpre fpost)
	(assign `((,(first sobs) +array_length)) `(,eitr))
	(vp-simd vp-load-rcr sobs (list +array_begin) sitrs)
	(vp-shl-cr (log2 +ptr_size) eitr)
	(vp-add-rr (first sitrs) eitr)
	(if fpre (fpre))
	(nums-loop-until sitrs elms eitr :nil func)
	(if fpost (fpost)))

(defun nums-loop-until-idx (srcs elms idxs dst func)
	(loop-start)
		(each (# (assign (list (list %0 (first idxs))) (list %1))) srcs elms)
		(defq r (apply func elms))
		(if dst (assign (list r) (list (list dst (first idxs)))))
		(vp-add-cr +long_size (first idxs))
	(loop-until `(,(first idxs) = ,(last idxs))))

(defun nums-map-idx (sobs dobs elms sitrs ditrs idxs func &optional fpre fpost)
	(assign `((,(first sobs) +array_length)) `(,(last idxs)))
	(vp-simd vp-load-rcr (cat sobs dobs) (list +array_begin) (cat sitrs ditrs))
	(vp-xor-rr (first idxs) (first idxs))
	(vp-shl-cr (log2 +ptr_size) (last idxs))
	(if fpre (fpre))
	(nums-loop-until-idx sitrs elms idxs (first ditrs) func)
	(if fpost (fpost)))

(defun nums-reduce-idx (sobs elms sitrs idxs func &optional fpre fpost)
	(assign `((,(first sobs) +array_length)) `(,(last idxs)))
	(vp-simd vp-load-rcr sobs (list +array_begin) sitrs)
	(vp-xor-rr (first idxs) (first idxs))
	(vp-shl-cr (log2 +ptr_size) (last idxs))
	(if fpre (fpre))
	(nums-loop-until-idx sitrs elms idxs :nil func)
	(if fpost (fpost)))

;;;;;;;;;;;;;;;;;;;;;
; vector op bindings
;;;;;;;;;;;;;;;;;;;;;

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

;;;;;;;;;;;;;;;;;;;;;
; vector conversions
;;;;;;;;;;;;;;;;;;;;;

;the kinds of vector, by the number :nums :kind gives
;quoted twice, as a + name is put in place where it is used
(defq +nums_kinds ''(:nums :fixeds :doubles :floats)
	;a convert's sources: the kinds of number 0 to 3, then a raw kind of
	;bytes, shorts or ints, 4 6 and 8, each unsigned, and signed one more
	+nums_froms ''(:nums :fixeds :doubles :floats (1 :nil) (1 :t) (2 :nil) (2 :t) (4 :nil) (4 :t)))

(defun nums-step (kind)
	;the bytes of an element of a kind
	(if (eql kind :floats) +int_size +long_size))

(defun nums-load (kind s tmp)
	;the element of a kind at s into :d0 as a double, :d1 the recip of a
	;fixed's one
	(case kind
		(:nums (assign `((,s 0)) `(,tmp)) (vp-cvt-rd tmp :d0))
		(:fixeds (assign `((,s 0)) `(,tmp)) (vp-cvt-rd tmp :d0) (vp-mul-dd :d1 :d0))
		(:doubles (assign `((,s 0)) '(:d0)))
		(:floats (assign `((,s 0 i)) '(:f0)) (vp-cvt-fd :f0 :d0))))

(defun nums-store (kind d tmp)
	;:d0, a double, as the element of a kind at d, :d2 a fixed's one, ints
	;and fixeds truncated as n2i and n2q do a double
	(case kind
		(:nums (vp-cvt-dr :d0 tmp) (assign `(,tmp) `((,d 0))))
		(:fixeds (vp-mul-dd :d2 :d0) (vp-cvt-dr :d0 tmp) (assign `(,tmp) `((,d 0))))
		(:doubles (assign '(:d0) `((,d 0))))
		(:floats (vp-cvt-df :d0 :f0) (assign '(:f0) `((,d 0 i))))))

(defun nums-convert-pair (from to s d len tmp)
	;len elements of the kind from at s, as the kind to at d: the same kind
	;its bits, nums and fixeds by a shift as n2q and n2i, the rest by a
	;double
	(vpif `(,len /= 0))
		(loop-start)
			(cond
				((list? from)
					;a raw element, its bits read signed or not, an integer
					(bind '(w signed) from)
					(assign (list (list s 0 (elem-get (if signed '(:nil b s :nil i) '(:nil ub us :nil ui)) w))) `(,tmp))
					(case to
						(:nums (assign `(,tmp) `((,d 0))))
						(:fixeds (vp-shl-cr +fp_shift tmp) (assign `(,tmp) `((,d 0))))
						(:t (vp-cvt-rd tmp :d0) (nums-store to d tmp))))
				((eql from to)
					(if (eql to :floats)
						(assign `((,s 0 ui)) `(,tmp))
						(assign `((,s 0)) `(,tmp)))
					(if (eql to :floats)
						(assign `(,tmp) `((,d 0 i)))
						(assign `(,tmp) `((,d 0)))))
				((and (eql from :nums) (eql to :fixeds))
					(assign `((,s 0)) `(,tmp))
					(vp-shl-cr +fp_shift tmp)
					(assign `(,tmp) `((,d 0))))
				((and (eql from :fixeds) (eql to :nums))
					(assign `((,s 0)) `(,tmp))
					(vp-asr-cr +fp_shift tmp)
					(assign `(,tmp) `((,d 0))))
				(:t (nums-load from s tmp)
					(nums-store to d tmp)))
			(vp-add-cr (if (list? from) (first from) (nums-step from)) s)
			(vp-add-cr (nums-step to) d)
			(vp-sub-cr 1 len)
		(loop-until `(,len = 0))
	(endif))

(defun nums-convert-method (cls to)
	;the body of the :convert of a class whose elements are of the kind to:
	;made the length of the source, each of its elements converted from
	;whichever kind the source is, chosen once
	;the sign of a raw source in d, :r3, which the set_cap and :kind
	;leave as it is, so it is not pushed
	(vp-rdef (dst src s d len tmp kind))
	(entry cls :convert `(,dst ,src ,d))
	(assign `((,src +array_length)) `(,len))
	(vp-push dst src len)
	(call :nums :set_cap `(,dst ,len) :nil :r2)
	(vp-pop dst src len)
	(assign `(,len) `((,dst +array_length)))
	(vp-push dst)
	(call :nums :kind `(,src) `(,src ,kind))
	(vp-pop dst)
	;a raw kind, signed one more
	(vpif `(,kind >= 4))
		(vp-add-rr d kind)
	(endif)
	(assign `((,dst +array_begin) (,src +array_begin)) `(,d ,s))
	(vp-lea-pr 'fn_consts tmp)
	(load-fields tmp
		(fn-consts (recip (n2d (<< 1 +fp_shift))) (n2d (<< 1 +fp_shift)))
		'(:d1 :d2))
	(switch)
	(each (lambda (from)
			(vpcase `(,kind = ,(!)))
				(nums-convert-pair from to s d len tmp)
				(break))
		+nums_froms)
	(endswitch)
	(exit cls :convert `(,dst))
	(vp-ret))

(defun nums-narrow-pair (from w s d len tmp)
	;len elements of the kind from at s, each an integer as n2i makes it,
	;its low w bytes at d
	(vpif `(,len /= 0))
		(loop-start)
			(case from
				(:nums (assign `((,s 0)) `(,tmp)))
				(:fixeds (assign `((,s 0)) `(,tmp)) (vp-asr-cr +fp_shift tmp))
				(:t (nums-load from s tmp) (vp-cvt-dr :d0 tmp)))
			(assign `(,tmp) (list (list d 0 (elem-get '(:nil b s :nil i) w))))
			(vp-add-cr (nums-step from) s)
			(vp-add-cr w d)
			(vp-sub-cr 1 len)
		(loop-until `(,len = 0))
	(endif))

