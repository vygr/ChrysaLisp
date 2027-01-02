;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; of each expert a token has, after ./pick.shader has said which: how much it is
; to count, of 1 for them all, and if they are for a few tokens who of its team
; wants it, which every thread that is at that expert then has only to read
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sharing.shader")

;are they for a few tokens, that share
(definput :int few 0)

(defun wanted-by :int (:int token e)
	;where among those a token wants an expert is, -1 if it is not
	(defq out -1)
	(when (< token tokens) (for (p 0 +picked) (if (= (picked-by token p) e) (setq out p))))
	out)

(defun main :void (:int i)
	(defq token (/ i +picked) k (- i (* token +picked)) at (+ picks (* token +pick_size)) much (elem-get work (+ at +picked k)) all 0.0)
	(for (j 0 +picked) (setq all (+ all (exp (- (elem-get work (+ at +picked j)) much)))))
	(elem-set work (+ at +pick_shares k) (/ 1.0 all))
	(when (= few 1)
		(defq start (* (/ token team) team) e (picked-by token k) count 0 first_one 0 second_one -1 to (+ at +pick_wants (* k +want_size)))
		(for (n 0 team)
			(defq line (- team 1 n) p (wanted-by (+ start line) e) one (if (< p 0) -1 (+ (* line +taken) p)))
			(if (>= p 0) (setq count (+ count 1) second_one first_one first_one one))
			(elem-set work (+ to 2 line) (float one)))
		(elem-set work to (float first_one))
		(elem-set work (+ to 1) (float count))
		(when (<= count 2)
			(elem-set work (+ to 2) (float first_one))
			(elem-set work (+ to 3) (float (if (= count 2) second_one -1)))
			(for (line 2 team) (elem-set work (+ to 2 line) -1.0)))))
