;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; chance, numbers as if at random, for a kernel to import
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a number from 0 to 1, never 0, of three: small ints only, so the same in 32
;bits as in 64
(defun chance :float (:int a b c)
	(defq x (logand (+ (* a 1597) (* b 511) (* c 31) 7919) 0xfffff))
	(for (i 0 4)
		(setq x (logand (+ (* x 1229) (logxor (>> x 7) (+ (logand b 0xffff) (* c 97))) 5987) 0xfffff))
		(setq x (logxor x (logand (* (+ (logand a 1023) i 1) 911) 0xfffff))))
	(/ (+ (float x) 0.5) 1048576.0))
