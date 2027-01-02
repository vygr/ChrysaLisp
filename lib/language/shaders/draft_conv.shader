;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each token of a guess with the one before it, by as much as is the layer's and
; as much more as the token itself says, a group of numbers at a time
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
;what the token says, what is the layer's, and is it before what it is round or after
(definput :int says 0)
(definput :int base 0)
(definput :int side 0)
;what it is added to, less than 0 nothing
(definput :int rest -1)
(definput :int to 0)

(defun main :void (:int i)
	(defq token (/ i +wide) c (- i (* token +wide)) said (+ says (* token +draft_sides) (* side +draft_side) (/ c +draft_group))
		much (+ (* side 2 +wide) c)
		sum (* (elem-get work (+ from i)) (+ (half base much) (elem-get work said))))
	(if (> token 0) (setq sum (+ sum (* (elem-get work (+ from (- i +wide))) (+ (half base (+ much +wide)) (elem-get work (+ said +draft_groups)))))))
	(if (>= rest 0) (setq sum (+ sum (elem-get work (+ rest i)))))
	(elem-set work (+ to i) sum))
