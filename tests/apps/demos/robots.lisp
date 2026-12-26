(report-header "Robots: a course made of its name and its grade, and the boxes its pieces are made of")

(import "apps/demos/robots/plain.inc")
(import "lib/mesh/check.inc")

(defq rb_plan (course-plan "first light" 2))
(assert-eq "a course of a name and a grade is the same every time" (str rb_plan) (str (course-plan "First  Light" 2)))
(assert-true "and another of another grade, or another name" (and (nql (str rb_plan) (str (course-plan "first light" 3)))
	(nql (str rb_plan) (str (course-plan "second light" 2)))))
(assert-list-eq "a gate at each end, and as many between as the grade has" (list +kind_gate +kind_gate (+ 2 +course_least (* 2 +course_more)))
	(list (first (first rb_plan)) (first (last rb_plan)) (length rb_plan)))

;how near two places are that are one
(defq +rb_near (const (n2d 0.001)))

;every grade of a few names
(defq rb_all (apply (const cat) (map (lambda (name) (apply (const cat) (map! (lambda () (list (course-plan name (!)))) '() 0 +grades))) '("elm" "oak" "ash"))))
(assert-true "no kind is next to its like, and the hard ones are of the higher grades only"
	(every (lambda (plan)
		(defq grade (/ (- (length plan) 2 +course_least) +course_more) was :nil)
		(every (lambda ((kind & hard &ignore))
			(defq ok (and (nql kind was) (<= kind (+ 8 grade)) (<= +double_0 hard +double_1))) (setq was kind) ok) plan)) rb_all))
(assert-true "it goes from square to square by their sides, and is on none twice, nor beside one of its own but the last and the next"
	(every (lambda (plan)
		(defq squares (map (lambda (piece) (slice piece +piece_east (inc +piece_north))) plan))
		(every (lambda ((x z))
			(defq i (!))
			(every (lambda ((x1 z1))
				(defq far (+ (abs (- x x1)) (abs (- z z1))) steps (abs (- (!) i)))
				(if (<= steps 1) (= far steps) (> far 1))) squares)) squares)) rb_all))
(assert-true "and along its middle there is no jump, and it ends where the last piece does"
	(every (lambda (plan)
		(defq long (course-long plan) many 200 step (/ long (n2d many)) was (course-at plan +double_0))
		(some! (lambda () (defq at (course-at plan (* step (n2d (!)))) ok (<= (vec-dist at was) (+ (* step (const (n2d 1.02))) +rb_near))) (setq was at) ok) '() :t 0 (inc many))) rb_all))
(assert-true "a piece is come onto where the last one is left, and as high"
	(every (lambda (plan)
		(every (lambda (piece)
			(defq m (piece-model piece) start (doubles (elem-get m 3) (elem-get m 7) (elem-get m 11)))
			(< (vec-dist start (course-at plan (- (* (n2d (!)) +piece_long) (const (n2d 0.0005))))) +rb_near)) plan)) rb_all))
(assert-true "every level is one there is, and only a climb goes to another, one up or down"
	(every (lambda (plan)
		(every (lambda (piece)
			(enum-bind +piece piece kind seed hard held state east north way level rise)
			(and (<= 0 level (dec +levels)) (<= 0 (+ level rise) (dec +levels)) (= (abs rise) (if (= kind +kind_climb) 1 0)))) plan)) rb_all))
(assert-list-eq "there are climbs up and climbs down" '(-1 0 1)
	(unique (sort (map (const last) (apply (const cat) rb_all)) (const -))))
(assert-eq "every kind there is comes in one of them" +kind_size
	(length (unique (sort (map (const first) (apply (const cat) rb_all)) (const -)))))

;what every piece has to keep to, for any to follow any
(defq rb_pieces (apply (const cat) rb_all) rb_near +rb_near)
(assert-true "every box of a piece has a size, and is within it, end to end and side to side"
	(every (lambda (piece)
		(defq verts (boxes-verts (piece-boxes piece)))
		(bind '(lo hi) (vec-bounds-box verts 9))
		(and (every (lambda ((& half &ignore)) (every (# (> %0 +double_0)) half)) (piece-boxes piece))
			(<= (- (neg +piece_half) rb_near) (first lo)) (<= (first hi) (+ +piece_half rb_near))
			(<= (abs (third lo)) rb_near) (<= (abs (- (third hi) +piece_long)) rb_near)
			;down to the ground and no further
			(< (abs (+ (second lo) +ground_down (* +level_high (n2d (elem-get piece +piece_level))))) rb_near))) rb_pieces))
(assert-true "and both its ends are flat, all the way across, its floor at 0 where it starts and at its rise where it ends"
	(every (lambda (piece)
		(defq end (* +level_high (n2d (elem-get piece +piece_rise))) boxes (piece-boxes piece)
			flat (lambda (high z) (some (lambda ((at half pitch &ignore))
				(and (= pitch +double_0) (< (abs (- (+ (second at) (second half)) high)) rb_near) (< (abs (- (first half) +piece_half)) rb_near)
					(<= (- (third at) (third half) rb_near) z (+ (third at) (third half) rb_near)))) boxes)))
		(and (flat +double_0 +double_0) (flat end +piece_long))) rb_pieces))

;the faces of a box, turned or not: each triangle goes round the way its
;normal is, and that is out of the box
(defq rb_box (list (doubles +double_1 +double_2 +double_3) (doubles +double_1/2 +double_1 +double_2) (const (n2d 0.4)) +skin_steel)
	rb_verts (boxes-verts (list rb_box)) rb_tri (* 3 9))
(assert-eq "a box is twelve triangles" (* 12 rb_tri) (length rb_verts))
(assert-true "each wound as its way out, of length 1, out of the box"
	(some! (lambda ()
		(defq at (* (!) rb_tri) p (# (slice rb_verts (+ at (* %0 9)) (+ at (* %0 9) 3))) a (p 0) n (slice rb_verts (+ at 3) (+ at 6))
			around (vec-cross-3d (nums-sub (p 1) a) (nums-sub (p 2) a)))
		(and (> (vec-dot around n) +double_0) (< (abs (- (vec-length n) +double_1)) rb_near) (> (vec-dot (nums-sub a (first rb_box)) n) +double_0)))
		'() :t 0 12))
(assert-true "a slope goes up as it goes along"
	(progn
		(defq boxes (piece-boxes (list +kind_ramp 1 +double_1 0 0 0 0 0 0 0)))
		(> (third (third boxes)) +double_0 (third (last boxes)))))
(bind '(rb_lo rb_hi) (vec-bounds-box (boxes-verts (plain-boxes)) 9))
(assert-true "the plain robot stands on the deck, and goes under a tunnel of any grade"
	(and (< (abs (second rb_lo)) rb_near) (< (second rb_hi) (const (n2d 0.9)))))
