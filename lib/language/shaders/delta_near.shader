;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much of what each token adds is there for each after it. An index is a token
; of a head, that goes through those after it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_block.shader")

(defun main :void (:int i)
	(defq which (/ i +delta_some) j (- i (* which +delta_some)) head (mod which value_heads) left_of 1.0
		met (+ meets (* (+ (* (+ (* (/ which value_heads) key_heads) (/ head (/ value_heads key_heads))) +delta_some) j) twice)))
	(for (t 0 +delta_some)
		(defq at (+ near (* (+ (* which +delta_some) t) twice) j) key 0.0 query 0.0)
		(when (>= t j)
			(when (> t j)
				(setq left_of (* left_of (gate which t 0)) key (* left_of (elem-get work (+ met t)))))
			(setq query (* left_of (elem-get work (+ met +delta_some t)))))
		(elem-set work at key)
		(elem-set work (+ at +delta_some) query)))
