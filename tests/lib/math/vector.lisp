;the vectors of lib/math/vector.inc one function at a time, each answer
;worked out by hand, from sides of 3 4 5 and the like. Rotations, the
;natives over many points and the balls are in vector_edges
(report-header "vector: distances, lines, boxes and polygons")

(import "lib/math/vector.inc")

(defun tv-d (&rest _)
	; (tv-d num ...) -> doubles
	(nums-convert (apply (const nums) _) (doubles)))

(defun tv-near (a b)
	; (tv-near a b) -> :t | :nil
	;fixeds, as many of each and no two further apart than a few bits
	(and (= (length a) (length b)) (every (# (< (abs (- %0 %1)) 0.001)) a b)))

; --- making one, and its class ---

(assert-list-eq "the makers: fixeds" '((1.0 2.0) (1.0 2.0 3.0) (1.0 2.0 3.0 4.0))
	(list (Vec2-q 1.0 2.0) (Vec3-q 1.0 2.0 3.0) (Vec4-q 1.0 2.0 3.0 4.0)))
(assert-true "each a fixeds" (every (const fixeds??)
	(list (Vec2-q 1.0 2.0) (Vec3-q 1.0 2.0 3.0) (Vec4-q 1.0 2.0 3.0 4.0))))
(assert-list-eq "the makers: doubles" (list (tv-d 1 2 3) (tv-d 1 2 3 4))
	(list (Vec3-d +double_1 +double_2 +double_3) (Vec4-d +double_1 +double_2 +double_3 +double_4)))
(assert-true "each a doubles" (every (const doubles??)
	(list (Vec3-d +double_1 +double_1 +double_1) (Vec4-d +double_1 +double_1 +double_1 +double_1))))

; --- kept between two, and to an out ---

(assert-list-eq "vec-clamp: under, in and over" '(0 5 10)
	(vec-clamp (nums -3 5 12) (nums 0 0 0) (nums 10 10 10)))
(defq tv_in (nums -3 5 12) tv_out (nums 0 0 0))
(assert-true "with an out, that is what comes back" (eql tv_out (vec-clamp tv_in (nums 0 0 0) (nums 10 10 10) tv_out)))
(assert-list-eq "and it holds the answer" '(0 5 10) tv_out)
(assert-list-eq "and what was given is as it was" '(-3 5 12) tv_in)

; --- distances ---

(test-cases
	(vec-sdist (nums 1 1) (nums 4 5)) 25
	(vec-sdist (nums 4 5) (nums 1 1)) 25
	(vec-sdist (nums 1 2 3) (nums 1 2 3)) 0
	(vec-dist (fixeds 1.0 1.0) (fixeds 4.0 5.0)) 5.0
	(vec-dist (fixeds 0.0 0.0 0.0) (fixeds 2.0 3.0 6.0)) 7.0
	(vec-manhattan-distance (nums 1 1) (nums 4 -3)) 7
	(vec-manhattan-distance (nums 1 1 1) (nums 1 1 1)) 0
	(vec-chebyshev-distance (nums 1 1) (nums 4 -3)) 4
	(vec-chebyshev-distance (nums 9 1) (nums 2 3)) 7)

(defq tv_a (fixeds 1.0 1.0) tv_b (fixeds 4.0 5.0))
(vec-dist tv_a tv_b)
(assert-list-eq "a distance leaves its points as they were" '((1.0 1.0) (4.0 5.0)) (list tv_a tv_b))

;a line from 0 0 to 10 0: over it, off either end, at an end, on it
(test-cases
	(vec-dist-to-line (fixeds 5.0 3.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 3.0
	(vec-dist-to-line (fixeds -3.0 4.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 5.0
	(vec-dist-to-line (fixeds 13.0 -4.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 5.0
	(vec-dist-to-line (fixeds 10.0 2.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 2.0
	(vec-dist-to-line (fixeds 5.0 0.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 0.0
	(vec-dist-to-line (fixeds 3.0 4.0) (fixeds 0.0 0.0) (fixeds 0.0 0.0)) 5.0
	(vec-sdist-to-line (fixeds 5.0 3.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 9.0
	(vec-sdist-to-line (fixeds -3.0 4.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 25.0
	(vec-sdist-to-line (fixeds 13.0 -4.0) (fixeds 0.0 0.0) (fixeds 10.0 0.0)) 25.0
	(vec-sdist-to-line (fixeds 3.0 4.0) (fixeds 0.0 0.0) (fixeds 0.0 0.0)) 25.0)

; --- turned a quarter, and the area two make ---

(test-cases
	(vec-perp-2d (nums 3 4)) '(4 -3)
	(vec-perp-2d (list 0.0 1.0)) '(1.0 0.0)
	(vec-det (nums 3 0) (nums 0 4)) 12
	(vec-det (nums 0 4) (nums 3 0)) -12
	(vec-det (nums 2 3) (nums 4 6)) 0)

; --- the way a triangle faces ---

(defq tv_up (tv-d 0 0 1) tv_x (tv-d 1 0 0))
(assert-list-eq "counter clockwise, up" (tv-d 0 0 1)
	(vec-face-normal (tv-d 0 0 0) (tv-d 2 0 0) (tv-d 0 2 0) tv_x))
(assert-list-eq "clockwise, down" (tv-d 0 0 -1)
	(vec-face-normal (tv-d 0 0 0) (tv-d 0 2 0) (tv-d 2 0 0) tv_x))
(assert-true "no area, none itself" (eql tv_up (vec-face-normal (tv-d 0 0 0) (tv-d 1 1 1) (tv-d 2 2 2) tv_up)))
(assert-true "no area, a none along x" (eql tv_x (vec-face-normal (tv-d 0 0 0) (tv-d 1 1 1) (tv-d 2 2 2) tv_x)))
(assert-list-eq "a half square, its cross as long as that none's x" (tv-d 0 0 1)
	(vec-face-normal (tv-d 0 0 0) (tv-d 1 0 0) (tv-d 0 1 0) tv_x))

; --- where two lines cross ---

(assert-true "a place and a way each" (tv-near '(2.0 2.0)
	(vec-intersect-2d (fixeds 0.0 0.0) (fixeds 1.0 1.0) (fixeds 4.0 0.0) (fixeds -1.0 1.0))))
(assert-eq "side by side, nowhere" :nil
	(vec-intersect-2d (fixeds 0.0 0.0) (fixeds 1.0 1.0) (fixeds 4.0 0.0) (fixeds 1.0 1.0)))
(assert-true "two places each, past the ends of both" (tv-near '(5.0 5.0)
	(vec-intersect-lines-2d (fixeds 0.0 0.0) (fixeds 1.0 1.0) (fixeds 5.0 0.0) (fixeds 5.0 1.0))))
(assert-eq "side by side, nowhere, two places each" :nil
	(vec-intersect-lines-2d (fixeds 0.0 0.0) (fixeds 1.0 0.0) (fixeds 0.0 1.0) (fixeds 1.0 1.0)))

;do they meet between their ends: both ways round, as the sign of the area
;they make goes with it, short of it, end to end, and side by side
(test-cases
	(vec-collide-lines-2d (nums 0 0) (nums 4 4) (nums 0 4) (nums 4 0)) :t
	(vec-collide-lines-2d (nums 0 0) (nums 4 4) (nums 4 0) (nums 0 4)) :t
	(vec-collide-lines-2d (nums 0 0) (nums 1 1) (nums 0 4) (nums 4 0)) :nil
	(vec-collide-lines-2d (nums 0 0) (nums 1 1) (nums 4 0) (nums 0 4)) :nil
	(vec-collide-lines-2d (nums 0 4) (nums 4 0) (nums 0 0) (nums 1 1)) :nil
	(vec-collide-lines-2d (nums 4 0) (nums 0 4) (nums 0 0) (nums 1 1)) :nil
	(vec-collide-lines-2d (nums 0 0) (nums 2 2) (nums 2 2) (nums 4 0)) :t
	(vec-collide-lines-2d (nums 0 0) (nums 4 0) (nums 0 1) (nums 4 1)) :nil)

;with a width: apart by 2, a radius of 2 touches and one of 1 does not,
;whichever of the four ends it is that is near
(defun tv-thick (r a b c d)
	; (tv-thick r a b c d) -> :t | :nil
	(if (vec-collide-thick-lines-2d a b c d r) :t))
(test-cases
	(tv-thick 1.0 (fixeds 0.0 0.0) (fixeds 4.0 4.0) (fixeds 0.0 4.0) (fixeds 4.0 0.0)) :t
	(tv-thick 2.0 (fixeds 0.0 0.0) (fixeds 9.0 0.0) (fixeds 5.0 2.0) (fixeds 5.0 9.0)) :t
	(tv-thick 1.0 (fixeds 0.0 0.0) (fixeds 9.0 0.0) (fixeds 5.0 2.0) (fixeds 5.0 9.0)) :nil
	(tv-thick 2.0 (fixeds 0.0 0.0) (fixeds 9.0 0.0) (fixeds 5.0 9.0) (fixeds 5.0 2.0)) :t
	(tv-thick 2.0 (fixeds 5.0 2.0) (fixeds 5.0 9.0) (fixeds 0.0 0.0) (fixeds 9.0 0.0)) :t
	(tv-thick 2.0 (fixeds 5.0 9.0) (fixeds 5.0 2.0) (fixeds 0.0 0.0) (fixeds 9.0 0.0)) :t
	(tv-thick 1.0 (fixeds 5.0 9.0) (fixeds 5.0 2.0) (fixeds 0.0 0.0) (fixeds 9.0 0.0)) :nil)

; --- the box things are in ---

(assert-list-eq "vec-bounds-2d: of more paths than one" '((-2.0 -5.0) (7.0 4.0))
	(vec-bounds-2d (list (fixeds 0.0 4.0 7.0 0.0) (fixeds -2.0 1.0 3.0 -5.0))))
(defq tv_path (fixeds 3.0 3.0 1.0 1.0))
(assert-list-eq "of one, its first point not its least" '((1.0 1.0) (3.0 3.0)) (vec-bounds-2d (list tv_path)))
(assert-list-eq "which is as it was" '(3.0 3.0 1.0 1.0) tv_path)
(assert-list-eq "vec-bounds-box: of vertices" (list (tv-d -1 -5 0) (tv-d 4 2 9))
	(vec-bounds-box (tv-d -1 2 3 4 -5 0 0 0 9)))
(assert-list-eq "a stride of 5, what is between left out" (list (tv-d 1 1 1) (tv-d 2 3 4))
	(vec-bounds-box (tv-d 1 3 1 99 -99 2 1 4 -99 99) 5))

(test-cases
	(vec-box-join-2d '(0 0 2 2) '(5 -1 6 1)) '(0 -1 6 2)
	(vec-box-join-2d :nil '(5 -1 6 1)) '(5 -1 6 1)
	(vec-box-join-2d '(0 0 2 2) :nil) '(0 0 2 2)
	(vec-box-join-2d :nil :nil) :nil
	(vec-collide-boxes-2d '(0 0 4 4) '(3 3 6 6)) :t
	(vec-collide-boxes-2d '(0 0 9 9) '(3 3 6 6)) :t
	(vec-collide-boxes-2d '(0 0 4 4) '(4 0 6 4)) :nil
	(vec-collide-boxes-2d '(0 0 4 4) '(5 0 6 4)) :nil
	(vec-collide-boxes-2d '(0 0 4 4) '(0 5 4 6)) :nil
	(vec-collide-boxes-2d :nil '(0 5 4 6)) :nil
	(vec-collide-boxes-2d '(0 0 4 4) :nil) :nil)

;a box from 2 2 to 6 6: through it, in it, ending in it, short of it, past
;its corner, and along and by a side, up and across
(test-cases
	(vec-collide-line-box-2d 0.0 4.0 9.0 4.0 2.0 2.0 6.0 6.0) :t
	(vec-collide-line-box-2d 9.0 4.0 0.0 4.0 2.0 2.0 6.0 6.0) :t
	(vec-collide-line-box-2d 3.0 3.0 5.0 4.0 2.0 2.0 6.0 6.0) :t
	(vec-collide-line-box-2d 0.0 0.0 3.0 3.0 2.0 2.0 6.0 6.0) :t
	(vec-collide-line-box-2d 0.0 0.0 1.0 1.0 2.0 2.0 6.0 6.0) :nil
	(vec-collide-line-box-2d 0.0 6.0 3.0 9.0 2.0 2.0 6.0 6.0) :nil
	(vec-collide-line-box-2d 1.0 0.0 1.0 9.0 2.0 2.0 6.0 6.0) :nil
	(vec-collide-line-box-2d 4.0 0.0 4.0 9.0 2.0 2.0 6.0 6.0) :t
	(vec-collide-line-box-2d 0.0 7.0 9.0 7.0 2.0 2.0 6.0 6.0) :nil
	(vec-collide-line-box-2d 4.0 4.0 4.0 4.0 2.0 2.0 6.0 6.0) :t
	(vec-collide-line-box-2d 1.0 1.0 1.0 1.0 2.0 2.0 6.0 6.0) :nil)

(test-cases
	(vec-nearest-on-line-2d 5.0 3.0 0.0 0.0 10.0 0.0) '(5.0 0.0 0.5)
	(vec-nearest-on-line-2d -5.0 3.0 0.0 0.0 10.0 0.0) '(0.0 0.0 0.0)
	(vec-nearest-on-line-2d 15.0 3.0 0.0 0.0 10.0 0.0) '(10.0 0.0 1.0)
	(vec-nearest-on-line-2d 5.0 3.0 1.0 2.0 1.0 2.0) '(1.0 2.0 0.0))

; --- in a polygon or not ---

;a square with a square in it, drawn the same way round and the other way:
;by odd and even it is a hole either way, by winding only the other way
(defq tv_square (nums 0 0 9 0 9 9 0 9) tv_same (nums 3 3 6 3 6 6 3 6) tv_other (nums 3 3 3 6 6 6 6 3))
(test-cases
	(vec-point-in-polygon (nums 4 4) (list tv_square) 0) :t
	(vec-point-in-polygon (nums 4 4) (list tv_square) 1) :t
	(vec-point-in-polygon (nums 10 4) (list tv_square) 0) :nil
	(vec-point-in-polygon (nums 10 4) (list tv_square) 1) :nil
	(vec-point-in-polygon (nums -1 0) (list tv_square) 1) :nil
	(vec-point-in-polygon (nums 4 4) (list tv_square tv_same) 0) :nil
	(vec-point-in-polygon (nums 4 4) (list tv_square tv_same) 1) :t
	(vec-point-in-polygon (nums 4 4) (list tv_square tv_other) 0) :nil
	(vec-point-in-polygon (nums 4 4) (list tv_square tv_other) 1) :nil
	(vec-point-in-polygon (nums 1 1) (list tv_square tv_other) 1) :t
	(vec-point-in-polygon (nums 9 4) (list tv_square) 0) :t
	(vec-point-in-polygon (nums 0 0) (list tv_square) 0) :t
	(vec-point-in-polygon (nums 3 4) (list tv_square tv_other) 1) :t)

; --- brought round ---

(defq tv_n 5)
(test-cases
	(num-wrap 7 5) 2
	(num-wrap -1 5) 4
	(num-wrap -11 5) 4
	(num-wrap 5 tv_n) 0
	(num-wrap 0 tv_n) 0
	(vec-angle-wrap 0.0) 0.0
	(vec-angle-wrap +fp_pi) +fp_pi
	(vec-angle-wrap (+ +fp_2pi 1.0)) 1.0
	(vec-angle-wrap (- 1.0 (* +fp_2pi 3.0))) 1.0)
;-pi and a whole turn is a bit over pi in a fixed
(assert-true "vec-angle-wrap: -pi is brought to pi" (tv-near (list +fp_pi) (list (vec-angle-wrap (neg +fp_pi)))))

;boxes and lines of doubles, and numbers as doubles
(assert-list-eq "a place out of a box, how far" '(5 0) (map (# (n2i (vec-dist-to-box %0 (vec3-of 0 0 0) (vec3-of 10 10 10)))) (list (vec3-of 13 14 5) (vec3-of 1 9 4))))
(assert-true "the nearest of a line, on it, before it, past it, and of none"
	(every (lambda (p b at) (< (vec-dist (vec-nearest-on-line (apply (const vec3-of) p) (vec3-of 0 0 0) (apply (const vec3-of) b)) (apply (const vec3-of) at)) (const (n2d 0.0001))))
		'((4 3 0) (-4 3 0) (14 3 0) (4 3 0)) '((10 0 0) (10 0 0) (10 0 0) (0 0 0)) '((4 0 0) (0 0 0) (10 0 0) (0 0 0))))
(assert-list-eq "the box of places" (list (vec3-of 1 -5 3) (vec3-of 4 2 9)) (vec-box-of (list (vec3-of 1 2 3) (vec3-of 4 -5 9))))
(assert-list-eq "the box round boxes" (list (vec3-of -1 0 0) (vec3-of 5 6 7))
	(vec-box-round (list (list (vec3-of 0 0 0) (vec3-of 5 1 1)) (list (vec3-of -1 1 1) (vec3-of 0 6 7)))))
(assert-eq "numbers of any kind as doubles" (doubles +double_1 +double_1/2) (doubles-of '(1 0.5)))
