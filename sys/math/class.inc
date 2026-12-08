(include "lib/asm/class.inc")

;;;;;;;;;;;;;;;;;;;
; math static class
;;;;;;;;;;;;;;;;;;;

(def-class :sys_math :nil
	(dec-method :i_rand sys/math/i_rand :static (:r0) (:r0))
	(dec-method :q_sqrt sys/math/q_sqrt :static (:r0) (:r0))
	(dec-method :q_sin sys/math/q_sin :static (:r0) (:r0))
	(dec-method :q_cos sys/math/q_cos :static (:r0) (:r0))
	(dec-method :q_intersect sys/math/q_intersect :static (:r0 :r1 :r2 :r3 :r4 :r5 :r6 :r7) (:r0 :r1))
	(dec-method :q_dist_sqd sys/math/q_dist_sqd :static (:r0 :r1 :r2 :r3 :r4 :r5) (:r0))
	(dec-method :d_sin sys/math/d_sin :static (:d0) (:d0))
	(dec-method :d_cos sys/math/d_cos :static (:d0) (:d0))
	(dec-method :d_pow sys/math/d_pow :static (:d0 :d1) (:d0))
	(dec-method :d_exp sys/math/d_exp :static (:d0) (:d0))
	(dec-method :d_log sys/math/d_log :static (:d0) (:d0))
	(dec-method :d_tanh sys/math/d_tanh :static (:d0) (:d0))
	(dec-method :f_exp sys/math/f_exp :static (:f0) (:f0))
	(dec-method :f_tanh sys/math/f_tanh :static (:f0) (:f0))
	(dec-method :f_sin sys/math/f_sin :static (:f0) (:f0))
	(dec-method :f_cos sys/math/f_cos :static (:f0) (:f0))
	(dec-method :f_log sys/math/f_log :static (:f0) (:f0))
	(dec-method :d_atan sys/math/d_atan :static (:d0) (:d0))
	(dec-method :d_atan2 sys/math/d_atan2 :static (:d0 :d1) (:d0))
	(dec-method :d_asin sys/math/d_asin :static (:d0) (:d0))
	(dec-method :d_acos sys/math/d_acos :static (:d0) (:d0))
	(dec-method :f_atan sys/math/f_atan :static (:f0) (:f0))
	(dec-method :f_atan2 sys/math/f_atan2 :static (:f0 :f1) (:f0))
	(dec-method :f_asin sys/math/f_asin :static (:f0) (:f0))
	(dec-method :f_acos sys/math/f_acos :static (:f0) (:f0)))
