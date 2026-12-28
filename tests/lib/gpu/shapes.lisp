(report-header "GPU: shapes to draw, a sky's square, a globe and a tube")

(import "lib/gpu/shapes.inc")

(defq +sp_near (n2d 0.0001))

(defun sp-near? (a b)
	(< (abs (- a b)) +sp_near))

(defun sp-triangles (verts size)
	; (sp-triangles verts size) -> (((num ...) x 3) ...)
	(partition (partition (nums-convert verts (doubles)) size) 3))

(defun sp-place (vert)
	(slice vert 0 3))

(defun sp-normal ((a b c))
	;a triangle's, as long as twice its area, to the side it goes round
	;counter clockwise seen from
	(vec-cross-3d (nums-sub (sp-place b) (sp-place a)) (nums-sub (sp-place c) (sp-place a))))

;the square, corners of two numbers: each triangle a half of its 4, the way
;round that faces us, and all four corners there
(defq sp_sky (partition (partition (nums-convert (sky-verts) (doubles)) 2) 3))
(assert-true "a sky is two halves of the frame, facing us" (and (= (length sp_sky) 2)
	(every (lambda (((ax ay) (bx by) (cx cy)))
		(= (- (* (- bx ax) (- cy ay)) (* (- cx ax) (- by ay))) +double_4)) sp_sky)))
(assert-eq "from corner to corner" 4 (length (unique (sort (map (const str) (apply (const cat) sp_sky)) (const cmp)))))

;a globe of 8 round and 4 down: a quad is two triangles, one at a pole
(defq sp_globe (sp-triangles (globe-verts 8 4) 5))
(assert-eq "a globe's triangles, one a quad at each pole" (* 8 (+ 1 2 2 1)) (length sp_globe))
(assert-true "every corner is a unit from its middle" (every (lambda (tri)
	(every (# (sp-near? (vec-length (sp-place %0)) +double_1)) tri)) sp_globe))
(assert-true "each has some area, and faces out" (every (# (> (nums-dot (sp-normal %0) (sp-place (first %0))) +sp_near)) sp_globe))
(assert-true "where on the map is the way round and down from the north" (every (lambda (tri)
	(every (lambda ((x y z u v))
		(defq st (sin (* +double_pi v)))
		(and (sp-near? y (cos (* +double_pi v))) (sp-near? x (* st (sin (* +double_2pi u)))) (sp-near? z (* st (cos (* +double_2pi u))))))
		tri)) sp_globe))
(assert-true "the map is all of it, and no more" (every (lambda (at)
	(defq all (reduce (# (cat %0 (map (# (elem-get %0 at)) %1))) sp_globe (list)))
	(and (= (reduce (const min) all) +double_0) (= (reduce (const max) all) +double_1))) '(3 4)))
;a sixth of each corner by its triangle's normal: a ball's is 4 thirds of pi
(assert-true "closed, a little under a ball's volume" (< +double_4
	(/ (reduce (# (+ %0 (nums-dot (sp-normal %1) (sp-place (first %1))))) (sp-triangles (globe-verts 32 16) 5) +double_0) +double_6)
	(/ (* +double_4 +double_pi) +double_3)))

;a tube of 6 sides, half as wide at its foot
(defq sp_tube (sp-triangles (tube-verts 6 +double_1/2) 3))
(assert-eq "a tube's triangles, two a side" 12 (length sp_tube))
(assert-true "a unit wide at its top and as said at its foot, 1 down" (every (lambda (tri)
	(every (lambda ((x y z))
		(sp-near? (sqrt (+ (* x x) (* z z))) (cond ((= y +double_0) +double_1) ((= y +double_-1) +double_1/2) (:t +double_0)))) tri)) sp_tube))
(assert-true "each faces out" (every (lambda (tri)
	(defq mid (reduce (const nums-add) (map (const sp-place) tri)))
	(> (nums-dot (sp-normal tri) (doubles (first mid) +double_0 (third mid))) +sp_near)) sp_tube))
