;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much each expert a token has is to count, of 1 for them all, by how much
; ./pick.shader says each is wanted, after that
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int picks 0)

(defun main :void (:int i)
	(defq token (/ i +picked) k (- i (* token +picked)) at (+ picks (* token +pick_size)) much (elem-get work (+ at +picked k)) all 0.0)
	(for (j 0 +picked) (setq all (+ all (exp (- (elem-get work (+ at +picked j)) much)))))
	(elem-set work (+ at +pick_shares k) (/ 1.0 all)))
