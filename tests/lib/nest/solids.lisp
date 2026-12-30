;stands on the files of lib/nest .shader
;assures lib/nest/solids
(report-header "A shape as the boxes and balls it is met by")
(import "lib/nest/solids.inc")

(defun to-at (x y z)
	; (to-at num num num) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defun to-in? (solids p)
	; (to-in? solids p) -> :t | :nil
	;is a place in any of them
	(some (lambda ((region mid turn))
			(defq q (quat-vec3-rot (quat-conj turn) (nums-sub p mid)))
			(if (eql (first region) :sphere) (<= (vec-length q) (second region)) (every (# (<= (abs %0) %1)) q (rest region))))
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
