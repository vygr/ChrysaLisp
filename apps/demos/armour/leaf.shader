;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a leaf's marks made again from its shape's codes and its
; instance, leaves.inc, for leaf_vertex.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/armour/kinds.inc")

(defun leaf-axis :float (:vec3 v :float a)
	;of a vec3, x, y or z, by a, a +leaf_axis
	(defq r (:z v))
	(if (kind-to a +leaf_axis_y) (setq r (:y v)))
	(if (kind-to a +leaf_axis_x) (setq r (:x v)))
	r)

(defun leaf-mark :float (:float code :vec3 l p start :float own cell)
	;a mark by its code, its +leaf_mode times +leaf_axes and its axis: from the
	;instance's start on the axis, from its own start, or a pane's bay or
	;storey and 0 to all but 1 across it; l the place in the shape, p in
	;the leaf, both before it is turned
	(defq m (floor (* code +leaf_axes_part)) a (- code (* m (float +leaf_axes))) r (+ (leaf-axis start a) (leaf-axis p a)))
	(if (kind-from m +leaf_mode_own) (setq r (+ own (leaf-axis p a))))
	(if (kind-from m +leaf_mode_pane) (setq r (+ cell (* (leaf-axis l a) +pane_across))))
	r)
