;;;;;;;;;;;;;;;;
; a running mean
;;;;;;;;;;;;;;;;

(defclass Mean (most) :nil
	; (Mean most) -> mean
	;the mean of the last most of the whole numbers it is given
	(def this :ring (fill (nums) most 0) :at 0 :num 0 :sum 0)

	(defmethod :next (val)
		; (. mean :next val) -> num
		;val is one more of them, and the mean with it
		(raise :ring :at :num :sum)
		(defq most (length ring))
		(setq sum (+ (- sum (elem-get ring at)) val) num (min most (inc num)))
		(elem-set ring at val)
		(setq at (% (inc at) most))
		(lower :at :num :sum)
		(/ sum num)))
