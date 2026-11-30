;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's trees, a kernel: every tree of a kind put in place, its
; mesh, trees.inc, moved, turned about its foot, sized and tinted, a
; vertex an index, tree after tree, as the shaders want it. A vertex
; of the mesh is x y z, its normal, 0 for the crown or 1 for the
; trunk, one more, and its place and normal on the crown a level
; coarser; a tree x y z, its size, the cosine and sine of its turn, its
; tint and one more; a vertex placed x y z 1, its normal, its paint, the
; tree's tint for the crown and 2 and more for the trunk, and its place
; and normal a level coarser, placed the same.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer unit :float :read)
(defbuffer trees :float :read)
(defbuffer out :float :write)
;how many vertices the mesh has
(definput count :int 1)

(defun main :void ((i :int))
	(defq tree (/ i count) v (- i (* tree count)) u (* v 14) b (* tree 8) o (* i 14)
		x (elem-get unit u) y (elem-get unit (+ u 1)) z (elem-get unit (+ u 2))
		c (elem-get trees (+ b 4)) s (elem-get trees (+ b 5)) k (elem-get trees (+ b 3)))
	(elem-set out o (+ (elem-get trees b) (* k (- (* c x) (* s z)))))
	(elem-set out (+ o 1) (+ (elem-get trees (+ b 1)) (* k (+ y 1.0))))
	(elem-set out (+ o 2) (+ (elem-get trees (+ b 2)) (* k (+ (* s x) (* c z)))))
	(elem-set out (+ o 3) 1.0)
	(defq nx (elem-get unit (+ u 3)) nz (elem-get unit (+ u 5)))
	(elem-set out (+ o 4) (- (* c nx) (* s nz)))
	(elem-set out (+ o 5) (elem-get unit (+ u 4)))
	(elem-set out (+ o 6) (+ (* s nx) (* c nz)))
	(elem-set out (+ o 7) (+ (elem-get trees (+ b 6)) (* 2.0 (elem-get unit (+ u 6)))))
	(defq qx (elem-get unit (+ u 8)) qy (elem-get unit (+ u 9)) qz (elem-get unit (+ u 10))
		mx (elem-get unit (+ u 11)) mz (elem-get unit (+ u 13)))
	(elem-set out (+ o 8) (+ (elem-get trees b) (* k (- (* c qx) (* s qz)))))
	(elem-set out (+ o 9) (+ (elem-get trees (+ b 1)) (* k (+ qy 1.0))))
	(elem-set out (+ o 10) (+ (elem-get trees (+ b 2)) (* k (+ (* s qx) (* c qz)))))
	(elem-set out (+ o 11) (- (* c mx) (* s mz)))
	(elem-set out (+ o 12) (elem-get unit (+ u 12)))
	(elem-set out (+ o 13) (+ (* s mx) (* c mz))))
