;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what each expert lets through, by how much it is wanted, and then the one all
; tokens have
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sharing.shader")

;the parts of the experts, and the rows all tokens have
(definput :int from 0)
(definput :int parts 1)
(definput :int rows 0)
(definput :int to 0)
;are they for ./down_few.shader, each where the first of its team to want the expert has it
(definput :int few 0)
;or for ./down_many.shader, in the order the wants are filed in: where each of them is, and how many there are, 0 if not
(definput :int where 0)
(definput :int wants 0)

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
	(defq at i)
	(if (= few 1) (setq at (+ (spread token (if (= k +picked) k (first-of token (picked-by token k)))) c)))
	(if (> wants 0) (setq at (+ (* (if (= k +picked) (+ wants token) (int (elem-get work (+ where (* token +picked) k)))) +expert) c)))
	(elem-set work (+ to at) out))
