;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a leaf's marks made again from its shape's codes and its
; instance, leaves.inc, for leaf_vertex.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun leaf-axis :float (:vec3 v :float a)
	;of a vec3, x, y or z, by a, 0, 1 or 2
	(defq r (:z v))
	(if (< a 1.5) (setq r (:y v)))
	(if (< a 0.5) (setq r (:x v)))
	r)

(defun leaf-mark :float (:float code :vec3 l p start :float own cell)
	;a mark by its code, its way times 4 and its axis: 0 from the
	;instance's start on the axis, 1 from its own start, 2 a pane's bay or
	;storey and 0 to all but 1 across it; l the place in the shape, p in
	;the leaf, both before it is turned
	(defq m (floor (* code 0.25)) a (- code (* m 4.0)) r (+ (leaf-axis start a) (leaf-axis p a)))
	(if (> m 0.5) (setq r (+ own (leaf-axis p a))))
	(if (> m 1.5) (setq r (+ cell (* (leaf-axis l a) 0.999))))
	r)
