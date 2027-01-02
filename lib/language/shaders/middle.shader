;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each expert lets through, by how much it is wanted, and then the one all
; tokens have
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;the parts of the experts, those picked, and the rows all tokens have
(definput :int from 0)
(definput :int parts 8)
(definput :int picks 0)
(definput :int rows 0)
(definput :int to 0)

(defun main :void (:int i)
	(defq one (/ i +expert) c (- i (* one +expert)) token (/ one +taken) k (- one (* token +taken)) out 0.0)
	(cond
		((< k +picked)
			(defq at (+ from (* (+ (* token +picked) k) 2 +expert parts)) much (+ picks (* token +pick_size) +picked)
				most (elem-get work much) all 0.0)
			(for (j 0 +picked) (setq all (+ all (exp (- (elem-get work (+ much j)) most)))))
			(setq out (* (silu (parts-sum (+ at (* c parts)) parts)) (parts-sum (+ at (* (+ +expert c) parts)) parts)
				(/ (exp (- (elem-get work (+ much k)) most)) all))))
		(:t (defq at (+ rows (* token +choose_rows)))
			(setq out (* (silu (elem-get work (+ at +shared_gate c))) (elem-get work (+ at +shared_up c))
				(sigmoid (elem-get work (+ at +shared_much)))))))
	(elem-set work (+ to i) out))
