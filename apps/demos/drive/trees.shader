;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's trees, a kernel: every tree of a kind put in place, its
; mesh, trees.inc, moved, turned about its foot, sized and tinted, a
; vertex an index, tree after tree, as the shaders want it. A vertex
; of the mesh is x y z, its normal, 0 for the crown or 1 for the
; trunk, and one more; a tree x y z, its size, the cosine and sine of
; its turn, its tint and one more; a vertex placed x y z 1, its
; normal, and its paint, the tree's tint for the crown, 2 and more
; for the trunk, and less than -1 for the shadow, whose normal's up is
; the tree's size, half its height, for its shaders to cast it by.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defbuffer unit :float :read)
(defbuffer trees :float :read)
(defbuffer out :float :write)
;how many vertices the mesh has
(definput count :int 1)

(defun main :void ((i :int))
	(defq tree (/ i count) v (- i (* tree count)) u (* v 8) b (* tree 8) o (* i 8)
		x (elem-get unit u) y (elem-get unit (+ u 1)) z (elem-get unit (+ u 2))
		c (elem-get trees (+ b 4)) s (elem-get trees (+ b 5)) k (elem-get trees (+ b 3)))
	(elem-set out o (+ (elem-get trees b) (* k (- (* c x) (* s z)))))
	(elem-set out (+ o 1) (+ (elem-get trees (+ b 1)) (* k (+ y 1.0))))
	(elem-set out (+ o 2) (+ (elem-get trees (+ b 2)) (* k (+ (* s x) (* c z)))))
	(elem-set out (+ o 3) 1.0)
	(defq nx (elem-get unit (+ u 3)) nz (elem-get unit (+ u 5)))
	(elem-set out (+ o 4) (- (* c nx) (* s nz)))
	(elem-set out (+ o 5) (+ (elem-get unit (+ u 4)) (* k (max 0.0 (- (elem-get unit (+ u 6)))))))
	(elem-set out (+ o 6) (+ (* s nx) (* c nz)))
	(elem-set out (+ o 7) (+ (elem-get trees (+ b 6)) (* 2.0 (elem-get unit (+ u 6))))))
