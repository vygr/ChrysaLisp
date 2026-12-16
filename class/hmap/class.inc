(include "././list/class.inc")
(include "././hset/class.inc")
(include "./struct.inc")

(def-class :hmap :hset
	(dec-method :vtable class/hmap/vtable)
	(dec-method :type class/hmap/type :override)
	;a map is itself and no other, as the hset it is built on is, its :eql
	;that hset's, final
	(dec-method :deinit class/hmap/deinit :override)
	(dec-method :create class/hmap/create :static (:r0) (:r0))
	(dec-method :init class/hmap/init :static (:r0 :r1 :r2))
	(dec-method :cfind class/hmap/cfind :static (:r0 :r1 :r2) (:r0 :r1 :r2))
	(dec-method :pfind class/hmap/pfind :static (:r0 :r1) (:r0 :r1 :r2))
	(dec-method :pinsert class/hmap/pinsert :static (:r0 :r1 :r2) (:r0 :r1 :r2))
	(dec-method :each class/hmap/each :static (:r0 :r1 :r2) (:r0))
	(dec-method :copy class/hmap/copy :static (:r0 :r1) (:r0 :r1))
	(dec-method :resize class/hmap/resize :static (:r0 :r1) (:r0))
	(dec-method :list class/hmap/list :static (:r0) (:r0 :r1))
	(dec-method :search class/hmap/search :static (:r0 :r1) (:r0 :r1 :r2))
	(dec-method :set class/hmap/set :static (:r0 :r1 :r2) (:r0 :r1))
	(dec-method :get class/hmap/get :static (:r0 :r1) (:r0 :r1))
	(dec-method :set_parent class/hmap/set_parent :static (:r0 :r1) (:r0))
	(dec-method :each_callback class/obj/null :static (:r0 :r1 :r2))
	(dec-method :lisp_env class/hmap/lisp_env :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_def class/hmap/lisp_def :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_defq class/hmap/lisp_defq :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_set class/hmap/lisp_set :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_setq class/hmap/lisp_setq :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_get class/hmap/lisp_get :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_defx class/hmap/lisp_defx :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_undef class/hmap/lisp_undef :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_parent class/hmap/lisp_penv :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_list class/hmap/lisp_tolist :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_resize class/hmap/lisp_resize :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_copy class/hmap/lisp_copy :static (:r0 :r1) (:r0 :r1)))

;;;;;;;;;;;;;;;;
; inline methods
;;;;;;;;;;;;;;;;

(defun hmap-search (env key iter bucket begin end off tmp found not_found parents keep n)
	;inputs
	;env = hmap object (reg)
	;key = key str object (reg)
	;found = label to jump to with the key found
	;not_found = label to jump to if it is not there
	;parents = :t to go on to each parent of the hmap in turn, env walked
	;keep = registers the caller wants past a call that trashes :r0-:r6
	;n = number of this use in the function, for its labels
	;outputs
	;iter = found iterator (reg)
	;bucket = bucket list object (reg)
	;trashes
	;iter bucket begin end off tmp, and env with parents
	;info
	;emit the search of an hmap for a key, a sym or a str, in line, it is
	;the hot path of every symbol lookup and makes no call. The code that
	;follows it is the found label's: a key found by its slot jumps there,
	;one found by a scan falls into it. Not found, iter and bucket are
	;nothing.
	;
	;A map of one bucket, as a call environment is, is itself the bucket.
	;Of more, the bucket is chosen by the hash the key keeps, as :hset
	;:bucket has it, which is called only for a key not hashed yet, round
	;a push of those of env, key, off and keep it trashes.
	;
	;The key's slot, where it was last found, is tried first, as an
	;offset in bytes, made once for all the maps walked, against the bytes
	;the bucket holds: no end is made till a scan wants one.
	(defq have (sym (cat "hmap_have_" (str n))) multi (sym (cat "hmap_multi_" (str n)))
		slow (sym (cat "hmap_slow_" (str n))) scan_found (sym (cat "hmap_scan_" (str n)))
		keep (filter (# (find %0 '(:r0 :r1 :r2 :r3 :r4 :r5 :r6))) (cat (list env key off) keep)))
	(assign `((,key +str_hashslot)) `(,off))
	(vp-shl-cr (log2 (* +ptr_size 2)) off)
	(if parents (loop-start))
		;most are a single bucket, the hmap itself
		(assign `((,env +array_num_buckets)) `(,tmp))
		(vp-cpy-rr env bucket)
		(gotoif `(,tmp /= 1) multi)
	(vp-label have)
		(assign `((,bucket +array_length) (,bucket +array_begin)) `(,end ,begin))
		(vp-shl-cr (log2 +ptr_size) end)
		(vpif `(,off < ,end))
			;the key's last known slot
			(vp-lea-rrr begin off iter)
			(assign `((,iter 0)) `(,tmp))
			(gotoif `(,tmp = ,key) found)
		(endif)
		(vpif `(,end /= 0))
			;not it, so scan the bucket
			(vp-add-rr begin end)
			(vp-cpy-rr begin iter)
			(loop-start)
				(assign `((,iter 0)) `(,tmp))
				(gotoif `(,tmp = ,key) scan_found)
				(vp-add-cr (* +ptr_size 2) iter)
			(loop-until `(,iter = ,end))
		(endif)
	(when parents
		;not here, so on to the parent
		(assign `((,env +hmap_parent)) `(,env))
		(loop-until `(,env = 0)))
	(goto not_found)
(vp-label multi)
	;the bucket of the key, by the hash it keeps
	(assign `((,key +str_hashcode)) `(,bucket))
	(gotoif `(,bucket = 0) slow)
	(vp-sub-cr 1 tmp)
	(vp-and-rr tmp bucket)
	(assign `((,env +array_begin)) `(,begin))
	(vp-shl-cr (log2 +ptr_size) bucket)
	(vp-load-rrr begin bucket bucket)
	(goto have)
(vp-label slow)
	;a key not hashed yet, so the call
	(apply (const vp-push) keep)
	(call :hset :bucket `(,env ,key) `(& ,bucket))
	(apply (const vp-pop) keep)
	(goto have)
(vp-label scan_found)
	;note the slot for next time
	(vp-cpy-rr iter tmp)
	(vp-sub-rr begin tmp)
	(vp-shr-cr (log2 (* +ptr_size 2)) tmp)
	(assign `(,tmp) `((,key +str_hashslot))))
