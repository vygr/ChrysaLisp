;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; which of a few tokens want the same expert, for the kernels that read each
; expert the once for all of them: of four tokens in a row not two thirds of the
; experts they want are another, of eight a half. Each +product_few tokens are a
; team, and the first of it that wants an expert does it for all
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(defconst team 8)

;which expert each token wants in each of its places, and how many tokens there are
(definput :int picks 0)
(definput :int tokens 1)

(defun picked-by :int (:int token p)
	(int (elem-get work (+ picks (* token +pick_size) p))))

(defun place-of :int (:int token e)
	;where among those a token wants an expert is, -1 if it is not
	(defq out -1)
	(for (p 0 +picked) (if (= (picked-by token p) e) (setq out p)))
	out)

(defun first-of :int (:int token e)
	;whose an expert that this token wants is, of all that its team wants, +taken each
	(defq start (* (/ token team) team))
	(for (k 0 team)
		(when (>= (+ start k) token) (break))
		(defq p (place-of (+ start k) e))
		(if (>= p 0) (return (+ (* k +taken) p))))
	(+ (* (- token start) +taken) (place-of token e)))

(defun spread :int (:int token one)
	;where one of what a team wants has its +expert numbers of a token
	(* (+ (* token team +taken) one) +expert))
