(include "././list/class.inc")
(include "./struct.inc")

(def-class :hset :list
	(dec-method :vtable class/hset/vtable)
	(dec-method :type class/hset/type :override)
	;a set is itself and no other, whatever the two hold. A list is the
	;same as another by what is in it, and this is not a list to those
	;who use it
	(dec-method :eql class/obj/eql :final)
	(dec-method :create class/hset/create :static (:r0) (:r0))
	(dec-method :init class/hset/init :static (:r0 :r1 :r2))
	(dec-method :bucket class/hset/bucket :static (:r0 :r1) (:r0 :r2))
	(dec-method :cfind class/hset/cfind :static (:r0 :r1 :r2) (:r0 :r1 :r2))
	(dec-method :cinsert class/hset/cinsert :static (:r0 :r1 :r2) (:r0 :r1 :r2))
	(dec-method :each class/hset/each :static (:r0 :r1 :r2) (:r0))
	(dec-method :flush class/hset/flush :static (:r0) (:r0))
	(dec-method :each_callback class/obj/null :static (:r0 :r1 :r2)))

;;;;;;;;;;;;;;;;
; inline methods
;;;;;;;;;;;;;;;;

(defun hset-buckets (this num iter_begin iter_end saved_this)
	;emit the buckets of an hset, or of an hmap on it, after the list's
	;init: of num_buckets more than 1, that many lists, its length that
	(assign `((,this +array_num_buckets)) `(,num))
	(vpif `(,num /= 1))
		;more than one, so made up to a power of two: a key's bucket is
		;then the low bits of its hash, a mask and no divide, :hset :bucket
		(vp-cpy-cr 1 iter_begin)
		(loop-while `(,iter_begin < ,num))
			(vp-shl-cr 1 iter_begin)
		(loop-end)
		(vp-cpy-rr iter_begin num)
		(assign `(,num) `((,this +array_num_buckets)))
		(assign `(,num) `((,this +array_length)))
		(call :hset :set_cap `(,this ,num) `(,this) :r2)
		(class/array/get_both this iter_begin iter_end)
		(vp-cpy-rr this saved_this)
		(loop-start)
			(call :list :create :nil `((,iter_begin 0)))
			(vp-add-cr +ptr_size iter_begin)
		(loop-until `(,iter_begin = ,iter_end))
		(vp-cpy-rr saved_this this)
	(endif))
