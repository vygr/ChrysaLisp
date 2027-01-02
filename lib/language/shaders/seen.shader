;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the tokens a full attention looks at, which are a place each in a row of
; places: all of them while there are few, and past that those of the groups
; the index picked, and then the few that are of no whole group yet
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int past 0)
;what the index picked, and how many groups it may, 0 if it is not asked as all would be
(definput :int picks 0)
(definput :int picks_most 0)

(defun seen :int (:int token place)
	;the token that a place is of for one of these, -1 none
	(defq last_one (+ past token) out place)
	(when (> picks_most 0)
		(defq whole (/ (+ last_one 1) +index_group))
		(setq out (if (< place (* picks_most +index_group))
			(if (< (/ place +index_group) whole)
				(+ (* (int (elem-get work (+ picks (* token picks_most) (/ place +index_group)))) +index_group) (logand place (- +index_group 1))) -1)
			(+ (* (- whole picks_most) +index_group) place))))
	(if (> out last_one) -1 out))

(defun held :float (:int token place)
	;1 if there is a token at a place, else 0
	(if (< (seen token place) 0) 0.0 1.0))
