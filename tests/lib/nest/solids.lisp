;stands on the files of lib/nest .shader
;assures lib/nest/solids
(report-header "A shape as the boxes and balls it is met by")
(import "lib/nest/solids.inc")

(defun to-at (x y z)
	; (to-at num num num) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defun to-in? (solids p &optional near)
	; (to-in? solids p [near]) -> :t | :nil
	;is a place in any of them, or so near one
	(setd near +double_0)
	(some (lambda ((region mid turn))
			(defq q (quat-vec3-rot (quat-conj turn) (nums-sub p mid)))
			(if (eql (first region) :sphere) (<= (vec-length q) (+ (second region) near)) (every (# (<= (abs %0) (+ %1 near))) q (rest region))))
		solids))

(defun to-size (solids)
	; (to-size solids) -> num
	;how much room the boxes have, whole
	(n2i (reduce (# (+ %0 (* +double_8 (reduce (const *) (rest (first %1)))))) solids +double_0)))

(defq to_block (nest-solids (nest-shape (nest-part +nest_kind_box 1 '(4 3 2) '(1 0 0)) (nest-part +nest_kind_ball 1 '(2) '(0 9 0))) 1))
(assert-list-eq "a box and a ball are what they are" '(:box :sphere) (map (const first) (map (const first) to_block)))
(assert-list-eq "as big, and where they were" (list (to-at 1 0 0) (to-at 0 9 0)) (map (const second) to_block))
(defq to_rod (nest-solids (nest-shape (nest-part +nest_kind_rod 1 '(10 5))) 1))
(assert-true "a rod is boxes in its round, that all but fill it" (every (lambda (deg)
	(defq a (* (n2d deg) (/ +double_pi (const (n2d 180)))) way (doubles (cos a) +double_0 (sin a)))
	(and (to-in? to_rod (nums-scale way +double_8)) (not (to-in? to_rod (nums-scale way (const (n2d 10.1))))))) '(0 10 30 45 60 80 90 135 200 311)))

(defq to_wall (nest-solids (nest-solid (list (nest-shape (nest-part +nest_kind_box 1 '(20 10 2)))) (list (nest-shape (nest-part +nest_kind_box 1 '(4 5 3))))) 1))
(assert-eq "a wall with a hole through it is four boxes, one to each side of that" 4 (length to_wall))
(assert-eq "and has all the room of it but the hole" (- (* 40 20 4) (* 8 10 4)) (to-size to_wall))
(assert-list-eq "a place in the hole is in none, one by it is" '(:nil :t) (map (# (if (to-in? to_wall %0) :t :nil)) (list (to-at 0 0 0) (to-at 6 0 0))))
(defq to_wedge (nest-solids (nest-shape (nest-part +nest_kind_wedge 1 '(4 8 8))) 1))
(assert-true "a slope is steps, of half the room of its box to a step" (< (abs (- (to-size to_wedge) (* 8 16 8))) (* 8 16)))
(assert-list-eq "that go down along z" '(:t :nil) (map (# (if (to-in? to_wedge %0) :t :nil)) (list (to-at 0 6 -7) (to-at 0 6 7))))

(defq to_all (map! (const !) '() 0 200))
;a cone: a place on its side is by one of them and one a little out in none, all
;round and all the way up, be it wide at its foot or its top, with a point or cut short
(defun to-sides (solids foot top half out near)
	; (to-sides solids foot top half out near) -> num
	;how many places so far out from its side are so near any
	(length (filter (const identity) (map (lambda (i)
		(defq a (n2d i) k (/ (n2d (+ 2 (% (* i 7) 17))) (const (n2d 20))) r (+ foot (* k (- top foot)) out))
		(to-in? solids (doubles (* r (cos a)) (* half (- (* k +double_2) +double_1)) (* r (sin a))) near)) to_all))))
(each (lambda ((foot top half))
		(defq solids (nest-solids (nest-shape (nest-part +nest_kind_cone 1 (list foot half top))) 4) name (str foot " to " top) foot (n2d foot) top (n2d top) half (n2d half))
		(assert-eq (cat "all of the side of a cone is met, " name) 200 (to-sides solids foot top half +double_0 +double_3))
		(assert-eq (cat "and none far out from it, " name) 0 (to-sides solids foot top half +double_5 +double_0)))
	'((40 1 26) (1 40 26) (30 20 40) (20 20 30)))
(assert-eq "one too flat for that is cut up" 0 (length (filter (# (eql (first (first %0)) :sphere)) (nest-solids (nest-shape (nest-part +nest_kind_cone 1 '(40 2 1))) 4))))
