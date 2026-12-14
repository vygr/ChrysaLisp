;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A field for tests/mesh/test_field.lisp: a ball so big about 0, a
; dent taken out of it by a buffer of balls, x y z r each.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer dents :float :read)

(definput :float radius 0.5)
(definput :int dented 0)

(defun field :float (:vec3 p)
	(defq d (- (length p) radius))
	(for (i 0 4)
		(if (< i dented)
			(setq d (max d (- (elem-get dents (+ (* i 4) 3))
				(length (- p (vec3 (elem-get dents (* i 4)) (elem-get dents (+ (* i 4) 1)) (elem-get dents (+ (* i 4) 2))))))))))
	d)
