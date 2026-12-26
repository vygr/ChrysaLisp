;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each of many actors does, drawn from what their one network gives
; for what each sees: of each number of an act its mean the tanh of an
; output, and its spread learnt, ../rl_gpu.inc. An index for each actor. It
; is told in a row of its own: the act, the log of the chance of it, its
; value, and room for what it gained and what it earned from there on
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer out :float :read)
(defbuffer spreads :float :read)
(defbuffer told :float :write)
(definput :int acts 1)
;the step of a run it is, how many actors there are, and a number no other
;step has, for its chances; best 1 for the likeliest act and no chance in it
(definput :int step 0)
(definput :int actors 1)
(definput :int seed 1)
(definput :int best 0)
(defconst most_acts 64 half_log_2pi "0.918938533" two_pi "6.283185307")

;a number from 0 to 1, never 0, of three: small ints only, so the same in 32
;bits as in 64
(defun chance :float (:int a b c)
	(defq x (logand (+ (* a 1597) (* b 511) (* c 31) 7919) 0xfffff))
	(for (i 0 4)
		(setq x (logand (+ (* x 1229) (logxor (>> x 7) (+ (logand b 0xffff) (* c 97))) 5987) 0xfffff))
		(setq x (logxor x (logand (* (+ (logand a 1023) i 1) 911) 0xfffff))))
	(/ (+ (float x) 0.5) 1048576.0))

(defun main :void (:int i)
	(defq row (* (+ (* step actors) i) (+ acts 4)) from (* i (+ acts 1)) logp 0.0)
	(for (k 0 most_acts)
		(when (>= k acts) (break))
		(defq mean (tanh (elem-get out (+ from k))) log_sd (elem-get spreads k) z 0.0)
		(if (= best 0) (setq z (* (sqrt (* -2.0 (log (chance seed i (* 2 k))))) (cos (* two_pi (chance seed i (+ (* 2 k) 1)))))))
		(elem-set told (+ row k) (+ mean (* (exp log_sd) z)))
		(setq logp (- logp (* 0.5 z z) log_sd half_log_2pi)))
	(elem-set told (+ row acts) logp)
	(elem-set told (+ row acts 1) (elem-get out (+ from acts))))
