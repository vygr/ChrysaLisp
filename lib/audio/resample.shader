;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A loop of a sound played at another pitch, a kernel, of lib/audio/loop.inc
; and Drive's engine: a sample out for each index, read from the loop at so
; far on and so much further each time, round its end to its start,
; between its two samples there, as loud as gain. An engine's revs are the
; step. Played
; faster than it was made, each sample out is the mean of four read
; across the step, so what is too high to be played at that rate is
; taken out, not folded back down as a whine.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer loop :float :read)
(defbuffer out :float :write)
;where in the loop the first is, how far on each next is, how loud, and
;how long the loop is
(definput :float at 0.0)
(definput :float step 1.0)
(definput :float gain 1.0)
(definput :int long 1)

(defun tap :float (:float p)
	;the loop at p, round its end, between its two samples there
	(defq whole (floor p) f (- p whole)
		a (int (- whole (* (float long) (floor (/ whole (float long))))))
		b (+ a 1))
	(if (>= b long) (setq b 0))
	(+ (elem-get loop a) (* f (- (elem-get loop b) (elem-get loop a)))))

(defun main :void (:int i)
	(defq p (+ at (* step (float i))) spread (* 0.25 (max 0.0 (- step 1.0))))
	(elem-set out i (* gain 0.25 (+ (tap p) (tap (+ p spread)) (tap (+ p (* 2.0 spread))) (tap (+ p (* 3.0 spread)))))))
