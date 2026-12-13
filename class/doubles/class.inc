(include "././fixeds/class.inc")
(include "./struct.inc")

(def-class :doubles :fixeds
	(dec-method :vtable class/doubles/vtable)
	(dec-method :type class/doubles/type :override)
	(dec-method :create class/doubles/create)
	(dec-method :vcreate class/doubles/create :override)
	(dec-method :velement class/double/create :override)
	(dec-method :add class/doubles/add :override)
	(dec-method :sub class/doubles/sub :override)
	(dec-method :mul class/doubles/mul :override)
	(dec-method :dot class/doubles/dot :override)
	(dec-method :convert class/doubles/convert :override)
	(dec-method :add_scaled class/doubles/add_scaled :override)
	(dec-method :div class/doubles/div :override)
	(dec-method :mod class/doubles/mod :override)
	(dec-method :abs class/doubles/abs :override)
	(dec-method :sum class/doubles/sum :override)
	(dec-method :scale class/doubles/scale :override)
	(dec-method :min class/doubles/min :override)
	(dec-method :max class/doubles/max :override)
	(dec-method :frac class/doubles/frac :override)
	(dec-method :floor class/doubles/floor :override)
	(dec-method :ceil class/doubles/ceil :override)
	(dec-method :quant class/doubles/quant :static (:r0 :r1 :r2) (:r0))
	(dec-method :mat4x4_mul class/doubles/mat4x4_mul :static (:r0 :r1 :r2) (:r0))
	(dec-method :mat4x4_v4_mul class/doubles/mat4x4_v4_mul :static (:r0 :r1 :r2) (:r0))
	(dec-method :mat4x4_v3_mul class/doubles/mat4x4_v3_mul :static (:r0 :r1 :r2) (:r0))
	(dec-method :quat_mul class/doubles/quat_mul :static (:r0 :r1 :r2) (:r0))
	(dec-method :quat_v3_rot class/doubles/quat_v3_rot :static (:r0 :r1 :r2) (:r0))
	(dec-method :box_near class/doubles/box_near :static (:r0 :r1 :r2 :r3 :r4) (:r0))
	(dec-method :lisp_quant class/doubles/lisp_quant :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_mat4x4_mul class/doubles/lisp_mat4x4_mul :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_mat4x4_v4_mul class/doubles/lisp_mat4x4_v4_mul :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_mat4x4_v3_mul class/doubles/lisp_mat4x4_v3_mul :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_quat_mul class/doubles/lisp_quat_mul :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_quat_v3_rot class/doubles/lisp_quat_v3_rot :static (:r0 :r1) (:r0 :r1)))

;;;;;;;;;;;;;;;;;;;;;;;;
; quaternions, inline
;;;;;;;;;;;;;;;;;;;;;;;;

;the sums of a quaternion, each emitted where it is called, on the caller's
;own double registers, so the class's methods and a native that has its
;numbers in registers already, lib/physics/lisp.vp, are of the one source
;and give the same doubles

(defun quat-mul-sums (aw ax ay az bw bx by bz ow ox oy oz t)
	;the quaternion a b, each w x y z, the turn of b then a, to o; t a
	;register of its own, o none of a or b
	;w = aw bw - ax bx - ay by - az bz, x = aw bx + ax bw + ay bz - az by,
	;y = aw by - ax bz + ay bw + az bx, z = aw bz + ax by - ay bx + az bw
	(each (lambda ((to b0 op1 b1 op2 b2 op3 b3))
			(vp-cpy-dd aw to) (vp-mul-dd b0 to)
			(vp-cpy-dd ax t) (vp-mul-dd b1 t) (op1 t to)
			(vp-cpy-dd ay t) (vp-mul-dd b2 t) (op2 t to)
			(vp-cpy-dd az t) (vp-mul-dd b3 t) (op3 t to))
		`((,ow ,bw ,vp-sub-dd ,bx ,vp-sub-dd ,by ,vp-sub-dd ,bz)
		(,ox ,bx ,vp-add-dd ,bw ,vp-add-dd ,bz ,vp-sub-dd ,by)
		(,oy ,by ,vp-sub-dd ,bz ,vp-add-dd ,bw ,vp-add-dd ,bx)
		(,oz ,bz ,vp-add-dd ,by ,vp-sub-dd ,bx ,vp-add-dd ,bw))))

(defun quat-cross-row (to a b c d s)
	;to = a b - c d, a row of a cross, through s
	(vp-cpy-dd a to) (vp-mul-dd b to) (vp-cpy-dd c s) (vp-mul-dd d s) (vp-sub-dd s to))

(defun quat-v3-rot-sums (qw qx qy qz v0 v1 v2 t0 t1 t2 c0 c1 c2 s)
	;the vec3 v turned by the quaternion q, of length 1, w x y z, in
	;place: t the cross of u, q's x y z, and v, twice; v + w t + the cross
	;of u and t. t, c and s registers of its own
	;t = 2 (u x v)
	(quat-cross-row t0 qy v2 qz v1 s) (quat-cross-row t1 qz v0 qx v2 s) (quat-cross-row t2 qx v1 qy v0 s)
	(vp-simd vp-add-dd `(,t0 ,t1 ,t2) `(,t0 ,t1 ,t2))
	;c = u x t
	(quat-cross-row c0 qy t2 qz t1 s) (quat-cross-row c1 qz t0 qx t2 s) (quat-cross-row c2 qx t1 qy t0 s)
	;v + w t + c
	(vp-simd vp-mul-dd `(,qw) `(,t0 ,t1 ,t2))
	(vp-simd vp-add-dd `(,t0 ,t1 ,t2) `(,v0 ,v1 ,v2))
	(vp-simd vp-add-dd `(,c0 ,c1 ,c2) `(,v0 ,v1 ,v2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a doubles given to a binding
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun doubles-vec (obj n err work &optional vtable keep)
	;obj, a register, a doubles of at least n, else to err, then its data,
	;or obj still if keep: what a binding asks of each vector it is given
	;before it reads or writes it. work a register of its own; vtable a
	;register that holds the vtable of a doubles, where a loop asks it of
	;many, else it is loaded each time, into :r14
	(cond
		(vtable
			(assign `((,obj +obj_vtable)) `(,work))
			(gotoif `(,work /= ,vtable) err))
		(:t (assign `((,obj +obj_vtable) (@ ,(f-path :doubles :vtable))) `(,work :r14))
			(gotoif `(,work /= :r14) err)))
	(assign `((,obj +array_length)) `(,work))
	(gotoif `(,work < ,n) err)
	(unless keep (assign `((,obj +array_begin)) `(,obj))))
