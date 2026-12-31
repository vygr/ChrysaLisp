;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; many readings of one thing in one check, that says by name which is wrong
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun untrue (&rest rows)
	; (untrue [name so] ...) -> (name ...)
	;what is not so, by name, of what should be. The readings are taken in
	;order, so one may do the next thing first, by a (progn)
	(filter (# %0) (map (lambda ((name so)) (if so :nil name)) (partition rows 2))))
