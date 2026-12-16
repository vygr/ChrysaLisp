(include "././list/class.inc")
(include "./struct.inc")

(def-class :pset :list
	(dec-method :vtable class/pset/vtable)
	(dec-method :type class/pset/type :override)
	;a set is itself and no other, whatever the two hold, class/hset/class.inc
	(dec-method :eql class/obj/eql :final)
	(dec-method :create class/pset/create)
	(dec-method :vcreate class/pset/create :override)
	(dec-method :pfind class/pset/find :virtual (:r0 :r1) (:r0 :r1 :r7))
	(dec-method :pinsert class/pset/insert :virtual (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_pset class/pset/lisp_pset :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_pfindi class/pset/lisp_pfindi :static (:r0 :r1) (:r0 :r1)))

;;;;;;;;;;;;;;;;
; inline methods
;;;;;;;;;;;;;;;;

(defun pset-slot (lst key begin end off iter tmp miss stride)
	;inputs
	;lst = pset, or pmap, object (reg)
	;key = key sym, or str, object (reg)
	;miss = label to jump to if the key is not at its slot
	;stride = bytes of an entry, a key, or a key and its value
	;outputs
	;iter = found iterator (reg)
	;begin = begin iterator (reg)
	;end = bytes the list holds (reg)
	;trashes
	;begin end off iter tmp
	;info
	;emit the look at where a key was last found, its slot, for the key
	;itself: the hot path of every (pfind), and so of every (case). Falls
	;out with iter the place of the key, or jumps to miss, the slot past
	;the end or another's. The slot is tried as an offset in bytes against
	;the bytes the list holds, so no end is made till a scan wants one.
	(assign `((,key +str_hashslot) (,lst +array_length) (,lst +array_begin)) `(,off ,end ,begin))
	(vp-shl-cr (log2 stride) off)
	(vp-shl-cr (log2 +ptr_size) end)
	(gotoif `(,off >= ,end) miss)
	(vp-lea-rrr begin off iter)
	(assign `((,iter 0)) `(,tmp))
	(gotoif `(,tmp /= ,key) miss))

(defun pset-scan (key begin end iter tmp found stride)
	;inputs
	;key = key sym object (reg)
	;begin end = as (pset-slot) left them at its miss
	;found = label to jump to with iter the place of the key
	;stride = bytes of an entry
	;trashes
	;end iter tmp
	;info
	;emit the scan for a sym by its address, after its slot missed. Falls
	;out not found.
	(vpif `(,end /= 0))
		(vp-add-rr begin end)
		(vp-cpy-rr begin iter)
		(loop-start)
			(assign `((,iter 0)) `(,tmp))
			(gotoif `(,tmp = ,key) found)
			(vp-add-cr stride iter)
		(loop-until `(,iter = ,end))
	(endif))

(defun pset-note (key begin iter tmp stride)
	;emit the note of where a key was found, its slot, for next time
	(vp-cpy-rr iter tmp)
	(vp-sub-rr begin tmp)
	(vp-shr-cr (log2 stride) tmp)
	(assign `(,tmp) `((,key +str_hashslot))))

(defun pset-find (cls stride)
	;emit the body of the :pfind of a :pset, or of a :pmap, an entry of it
	;stride bytes. A sym is found by its address, and stays in the
	;registers it came in. Any other key is found by its :eql, a call, so
	;goes to :r0 for it, and what lives over the call above what it trashes.
	;A str is first looked for at its slot, as a sym is, itself or one the
	;same as it.
	(vp-rdef (this key) (method-input :pset :pfind))
	(vp-rdef (vt sym_vt off iter tmp begin end) '(:r2 :r3 :r4 :r5 :r6 :r7 :r8))
	(vp-rdef (key1 key2) (method-input :obj :eql))
	(vp-rdef (e_iter e_this) '(:r9 :r10))

	(entry cls :pfind `(,this ,key))

	;key a symbol ?
	(assign `((,key +obj_vtable) (@ ,(f-path :sym :vtable))) `(,vt ,sym_vt))
	(gotoif `(,vt /= ,sym_vt) 'not_sym)
	(pset-slot this key begin end off iter tmp 'sym_scan stride)
(vp-label 'sym_hit)
	(exit cls :pfind `(,this ,iter ,begin))
	(vp-ret)

(vp-label 'sym_scan)
	;not at its slot, so scan with address
	(pset-scan key begin end iter tmp 'sym_found stride)
	(exit cls :pfind `(,this 0 ,begin))
	(vp-ret)

(vp-label 'sym_found)
	(pset-note key begin iter tmp stride)
	(goto 'sym_hit)

(vp-label 'not_sym)
	;:sym inherits from :str !
	(assign `((,sym_vt +obj_vtable)) `(,sym_vt))
	(class/array/get_both this begin end)
	(assign `(,this ,key) `(,e_this ,key1))
	(gotoif `(,begin = ,end) 'eql_none)
	(vpif `(,vt = ,sym_vt))
		;a str, at its slot ? The str itself, or one the same
		(assign `((,key1 +str_hashslot)) `(,e_iter))
		(vp-shl-cr (log2 stride) e_iter)
		(vp-add-rr begin e_iter)
		(vpif `(,e_iter < ,end))
			(assign `((,e_iter 0)) `(,key2))
			(gotoif `(,key2 = ,key1) 'eql_hit)
			(call :obj :eql `(,key1 ,key2) `(,key1 differ) :r2)
			(gotoif `(,differ = 0) 'eql_hit)
		(endif)
		;no, so scan with :eql, and note the slot
		(vp-cpy-rr begin e_iter)
		(loop-start)
			(call :obj :eql `(,key1 (,e_iter 0)) `(,key1 differ) :r2)
			(gotoif `(,differ = 0) 'str_found)
			(vp-add-cr stride e_iter)
		(loop-until `(,e_iter = ,end))
		(goto 'eql_none)
	(endif)
	;any other key, scan with :eql
	(vp-cpy-rr begin e_iter)
	(loop-start)
		(call :obj :eql `(,key1 (,e_iter 0)) `(,key1 differ) :r2)
		(gotoif `(,differ = 0) 'eql_hit)
		(vp-add-cr stride e_iter)
	(loop-until `(,e_iter = ,end))
(vp-label 'eql_none)
	(exit cls :pfind `(,e_this 0 ,begin))
	(vp-ret)

(vp-label 'str_found)
	(vp-cpy-rr e_iter tmp)
	(vp-sub-rr begin tmp)
	(vp-shr-cr (log2 stride) tmp)
	(assign `(,tmp) `((,key1 +str_hashslot)))
(vp-label 'eql_hit)
	(exit cls :pfind `(,e_this ,e_iter ,begin))
	(vp-ret))
