;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; which of a few tokens want the same expert, for the kernels that read each
; expert the once for all of them: of four tokens in a row not two thirds of the
; experts they want are another, of eight a half. Each +product_few tokens are a
; team, and the first of it that wants an expert does it for all. Who wants it is
; worked out once, ./pick_shares.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(defconst team 8)

;which expert each token wants in each of its places, and how many tokens there are
(definput :int picks 0)
(definput :int tokens 1)

(defun picked-by :int (:int token p)
	(int (elem-get work (+ picks (* token +pick_size) p))))

(defun want :int (:int token p what)
	;of the expert a token wants there: whose it is, of all that its team wants, +taken each, then how many of the team
	;want it, and then for each line of a product who that is, in the same way, -1 if nobody. One or two are the first of the
	;lines, and of more each has the line it has in the team
	(int (elem-get work (+ picks (* token +pick_size) +pick_wants (* p +want_size) what))))

(defun first-of :int (:int token p)
	(want token p 0))

(defun spread :int (:int token one)
	;where one of what a team wants has its +expert numbers of a token
	(+ (* (+ (* token team +taken) one) +expert) (* token +gap)))
