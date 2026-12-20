;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The VP of instances turned and moved as one, in place, made for the
; registers of the native that asks it: (quat-place), lib/math/lisp.vp, and
; what places many things in a call, lib/wreck/lisp.vp
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun floats-in (base at &rest regs)
	;floats one after another from at of base, to doubles
	(each (lambda (r) (vp-load-rcf base (* (+ at (!)) +int_size) (vp-reg-single r))) regs)
	(each (lambda (r) (vp-cvt-fd (vp-reg-single r) r)) regs))

(defun quat-place-all (insts end stride p q iter two)
	;the instances from insts to end, singles, one at least, stride bytes
	;apart, each turned by the doubles at q, w x y z, about the origin, then
	;moved by the three at p: its place the first three of it, its turn the
	;four from the fifth, x y z w. Trashes insts iter two and every double
	;the matrix of the turn, its nine, as (quat-mat4x4) makes them
	(vp-ddef (m0 m1 m2 m3 m4 m5 m6 m7 m8 x y z t0 t1 t2 t3))
	(vp-simd vp-load-rcd `(,q) '(0 8 16 24) `(,t3 ,x ,y ,z))
	;wx wy wz
	(vp-simd vp-cpy-dd `(,x ,y ,z) `(,t0 ,t1 ,t2))
	(vp-simd vp-mul-dd `(,t3) `(,t0 ,t1 ,t2))
	;xy xz yz, m1 m3 of xy and wz, m2 m6 of xz and wy, m5 m7 of yz and wx
	(vp-cpy-dd x m1) (vp-mul-dd y m1)
	(vp-cpy-dd x m2) (vp-mul-dd z m2)
	(vp-cpy-dd y m5) (vp-mul-dd z m5)
	(vp-simd vp-cpy-dd `(,m1 ,m2 ,m5) `(,m3 ,m6 ,m7))
	(vp-sub-dd t2 m1) (vp-add-dd t2 m3)
	(vp-add-dd t1 m2) (vp-sub-dd t1 m6)
	(vp-sub-dd t0 m5) (vp-add-dd t0 m7)
	;xx yy zz
	(vp-simd vp-mul-dd `(,x ,y ,z) `(,x ,y ,z))
	(vp-cpy-dd y m0) (vp-add-dd z m0)
	(vp-cpy-dd x m4) (vp-add-dd z m4)
	(vp-cpy-dd x m8) (vp-add-dd y m8)
	(vp-cpy-cr 2 two)
	(vp-cvt-rd two t3)
	(vp-simd vp-mul-dd `(,t3) `(,m0 ,m1 ,m2 ,m3 ,m4 ,m5 ,m6 ,m7 ,m8))
	(vp-cpy-cr 1 two)
	(vp-cvt-rd two t3)
	(vp-simd vp-cpy-dd `(,t3) `(,t0 ,t1 ,t2))
	(vp-simd vp-sub-dd `(,m0 ,m4 ,m8) `(,t0 ,t1 ,t2))
	(vp-simd vp-cpy-dd `(,t0 ,t1 ,t2) `(,m0 ,m4 ,m8))

	;the places
	(vp-cpy-rr insts iter)
	(loop-start)
		(floats-in iter 0 x y z)
		(each (lambda (row)
				(bind '(a b c) row)
				(vp-simd vp-cpy-dd (list a b c) `(,t0 ,t1 ,t2))
				(vp-simd vp-mul-dd `(,x ,y ,z) `(,t0 ,t1 ,t2))
				(vp-add-dd t1 t0)
				(vp-add-dd t2 t0)
				(vp-load-rcd p (* (!) +long_size) t3)
				(vp-add-dd t3 t0)
				(vp-cvt-df t0 (vp-reg-single t0))
				(vp-store-frc (vp-reg-single t0) iter (* (!) +int_size)))
			(list (list m0 m1 m2) (list m3 m4 m5) (list m6 m7 m8)))
		(vp-add-rr stride iter)
	(loop-until `(,iter = ,end))

	;the turns, q on the left of each
	(vp-ddef (a b c d na nb nc nd w x y z t0 t1 t2 t3))
	(vp-simd vp-load-rcd `(,q) '(0 8 16 24) `(,a ,b ,c ,d))
	(vp-simd vp-neg-dd `(,b ,c ,d) `(,nb ,nc ,nd))
	(loop-start)
		(floats-in insts 4 x y z w)
		(each (lambda (row)
				(vp-simd vp-cpy-dd (slice row 0 4) `(,t0 ,t1 ,t2 ,t3))
				(vp-simd vp-mul-dd `(,w ,x ,y ,z) `(,t0 ,t1 ,t2 ,t3))
				(vp-simd vp-add-dd `(,t1 ,t3) `(,t0 ,t2))
				(vp-add-dd t2 t0)
				(vp-cvt-df t0 (vp-reg-single t0))
				(vp-store-frc (vp-reg-single t0) insts (* (last row) +int_size)))
			(list (list a nb nc nd 7) (list b a nd c 4) (list c d a nb 5) (list d nc b a 6)))
		(vp-add-rr stride insts)
	(loop-until `(,insts = ,end)))
