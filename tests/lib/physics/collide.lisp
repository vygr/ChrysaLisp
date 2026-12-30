(report-header "Collide")

(import "lib/physics/collide.inc")
(import "lib/consts/numbers.inc")
(defq +c_30 (n2d 30) +c_100 (n2d 100))

;the types of the bodies here, each its own bit; a mask the types a body
;meets or a look finds
(bits +type 0
	(bit a b))

;places, near, and bounds
(defq +c_eps (/ +double_1 (n2d 1000000))
	c_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z)))
	c_d (lambda (a b) (/ (n2d a) (n2d b)))
	c_near (lambda (a b) (< (abs (- a b)) +c_eps))
	c_ball (lambda (r) (list :sphere (n2d r)))
	c_box (lambda (x y z) (list :box (n2d x) (n2d y) (n2d z)))
	c_ids (lambda (found) (sort (map (const first) found) (const -)))
	c_meet (lambda (a b d) (collide-meet a :nil b :nil d))
	;how far along a ray, or a ball swept, meets a bound at c, turned by q,
	;as the cast of a world of it alone has it, collide-cast
	c_ray (lambda (b c from way far r &optional q)
		(defq w (Collide +double_4))
		(. w :add c b +type_a :nil q)
		(if (defq hit (. w :cast from way far r)) (second hit)))
	c_eighth (quat-axis-angle (doubles +double_0 +double_1 +double_0) (/ +double_pi +double_4)))

;;;;;;;;;;;;;;;;;;;;;;;
; bounds, one with one
;;;;;;;;;;;;;;;;;;;;;;;

(assert-true "balls apart" (not (c_meet (c_ball 1) (c_ball 1) (c_at 3 0 0))))
(assert-true "balls touching, how deep and which way"
	(progn (bind '(depth way) (c_meet (c_ball 2) (c_ball 1) (c_at 2 0 0)))
		(and (c_near depth +double_1) (c_near (first way) +double_1))))
(assert-true "a ball by a box, out through its side"
	(progn (bind '(depth way) (c_meet (c_ball 1) (c_box 2 2 2) (doubles +double_0 +double_0 (neg (c_d 5 2)))))
		(and (c_near depth (c_d 1 2)) (c_near (third way) +double_-1))))
(assert-true "a box by a ball, the way from the box"
	(progn (bind '(depth way) (c_meet (c_box 2 2 2) (c_ball 1) (doubles +double_0 (neg (c_d 5 2)) +double_0)))
		(and (c_near depth (c_d 1 2)) (c_near (second way) +double_-1))))
(assert-true "a ball by a box's corner, round it" (not (c_meet (c_ball 1) (c_box 1 1 1) (c_at 2 2 0))))
(assert-true "boxes, by their least overlap"
	(progn (bind '(depth way) (c_meet (c_box 1 1 1) (c_box 1 1 1) (doubles (c_d 3 2) (c_d 1 2) +double_0)))
		(and (c_near depth (c_d 1 2)) (c_near (first way) +double_1))))
(assert-true "boxes apart" (not (c_meet (c_box 1 1 1) (c_box 1 1 1) (c_at 0 3 0))))
(assert-true "a ray to a ball" (c_near (c_ray (c_ball 1) (c_at 10 0 0) (c_at 0 0 0) (c_at 1 0 0) +c_100 +double_0) +double_9))
(assert-true "a ball swept to a ball" (c_near (c_ray (c_ball 1) (c_at 10 0 0) (c_at 0 0 0) (c_at 1 0 0) +c_100 +double_1) +double_8))
(assert-true "a ray past a ball" (not (c_ray (c_ball 1) (c_at 10 3 0) (c_at 0 0 0) (c_at 1 0 0) +c_100 +double_0)))
(assert-true "a ray short of a ball" (not (c_ray (c_ball 1) (c_at 10 0 0) (c_at 0 0 0) (c_at 1 0 0) +double_5 +double_0)))
(assert-true "a ray to a box" (c_near (c_ray (c_box 1 1 1) (c_at 0 0 -10) (c_at 0 0 0) (c_at 0 0 -1) +c_100 +double_0) +double_9))
(assert-true "a ray past a box" (not (c_ray (c_box 1 1 1) (c_at 3 0 -10) (c_at 0 0 0) (c_at 0 0 -1) +c_100 +double_0)))
(assert-true "from in a box" (c_near (c_ray (c_box 1 1 1) (c_at 0 0 0) (c_at 0 0 0) (c_at 0 0 -1) +c_100 +double_0) +double_0))

;;;;;;;;;
; a world
;;;;;;;;;

(defq c_w (Collide +double_4) c_a (. c_w :add (c_at 0 0 0) (c_ball 1) +type_a) c_b (. c_w :add (c_at 3 0 0) (c_ball 1) +type_a)
	c_c (. c_w :add (c_at 30 0 0) (c_box 1 1 1) +type_b))
(assert-list-eq "near a place" '(0 1) (c_ids (. c_w :near (doubles (c_d 3 2) +double_0 +double_0) +double_1)))
(assert-list-eq "near, of a mask" '(2) (c_ids (. c_w :near (c_at 30 0 0) +double_1 +type_b)))
(assert-list-eq "near, none of that mask" '() (c_ids (. c_w :near (c_at 30 0 0) +double_1 +type_a)))
(assert-eq "none touch yet" 0 (length (. c_w :pairs)))
(. c_w :move c_b (doubles (c_d 3 2) +double_0 +double_0))
(assert-eq "moved, they touch" "((0 1))" (str (map (# (slice %0 0 2)) (. c_w :pairs))))
(assert-list-eq "a ray meets the first" (list c_a) (slice (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100) 0 1))
(assert-true "how far along" (c_near (second (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100)) +double_9))
(assert-list-eq "a ray of a mask, the box" (list c_c) (slice (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100 +double_0 +type_b) 0 1))
(assert-eq "a ray that meets nothing" :nil (. c_w :cast (c_at -10 5 0) (c_at 1 0 0) +c_100))
;a body skipped is not met: what casts from inside itself, or what a shot
;has gone through, and on to the next
(assert-list-eq "a ray that skips the first meets the second" (list c_b)
	(slice (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100 +double_0 :nil (list c_a)) 0 1))
(assert-list-eq "skips two, the third" (list c_c)
	(slice (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100 +double_0 :nil (list c_a c_b)) 0 1))
(assert-eq "skips all there is, nothing" :nil
	(. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100 +double_0 :nil (list c_a c_b c_c)))
(assert-list-eq "from inside one, itself" (list c_a) (slice (. c_w :cast (c_at 0 0 0) (c_at -1 0 0) +c_100) 0 1))
(assert-eq "from inside one skipped, out of it" :nil
	(. c_w :cast (c_at 0 0 0) (c_at -1 0 0) +c_100 +double_0 :nil (list c_a)))
(assert-list-eq "a ball swept skips as a ray does" (list c_b)
	(slice (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100 +double_1/2 :nil (list c_a)) 0 1))
(assert-list-eq "none to skip, as none said" (list c_a)
	(slice (. c_w :cast (c_at -10 0 0) (c_at 1 0 0) +c_100 +double_0 :nil (list)) 0 1))

;a big one, met from cells away
(defq c_big (. c_w :add (c_at 10 0 0) (c_ball 9) (bit-mask +type_a +type_b)))
(assert-eq "a big one meets those far in it" (str (list (list c_b c_big)))
	(str (map (# (slice %0 0 2)) (filter (# (= (second %0) c_big)) (. c_w :pairs)))))
(assert-list-eq "and near finds it" (list c_big) (c_ids (. c_w :near (c_at 18 0 0) +double_1 +type_a)))
(. c_w :remove c_big)
(assert-list-eq "gone" '() (c_ids (. c_w :near (c_at 18 0 0) +double_1 +type_a)))
(assert-eq "its id had again" c_big (. c_w :add (c_at 50 50 50) (c_ball 1) +type_a))

;made exact by the app: these two only meet when much nearer
(. c_w :move c_b (doubles (c_d 3 2) +double_0 +double_0))
(assert-eq "an exact shape says not yet" 0
	(length (. c_w :pairs (lambda (w a b depth way) (if (> depth +double_1) (list depth way))))))
(. c_w :move c_b (doubles (c_d 1 2) +double_0 +double_0))
(assert-eq "and now" 1 (length (. c_w :pairs (lambda (w a b depth way) (if (> depth +double_1) (list depth way))))))

;a world that wraps: across its edge is near
(defq c_w (Collide +double_4 (doubles +c_100 +double_0 +c_100))
	c_a (. c_w :add (c_at 1 0 50) (c_ball 2) +type_a) c_b (. c_w :add (c_at 99 0 50) (c_ball 2) +type_a))
(assert-eq "they touch across the edge" 1 (length (. c_w :pairs)))
(assert-true "the way across it" (c_near (first (. c_w :apart (c_at 1 0 0) (c_at 99 0 0))) +double_-2))
(assert-list-eq "near across the edge" '(0 1) (c_ids (. c_w :near (c_at 0 0 50) +double_1)))
(assert-list-eq "a ray across the edge, the one before it" (list c_b) (slice (. c_w :cast (c_at 90 0 50) (c_at 1 0 0) (const (n2d 20))) 0 1))
(assert-true "across the edge, that one skipped, not it"
	(nql (first (. c_w :cast (c_at 90 0 50) (c_at 1 0 0) +c_30 +double_0 :nil (list c_b))) c_b))
(assert-eq "not round the way it does not wrap" 0
	(length (. (progn (defq c_v (Collide +double_4 (doubles +c_100 +double_0 +c_100)))
		(. c_v :add (c_at 0 1 0) (c_ball 1) +type_a) (. c_v :add (c_at 0 99 0) (c_ball 1) +type_a) c_v) :pairs)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; owners, sensors, and what is in a region
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a buoy: a tight body to hit, and a wide sensor for what is near it
(defq c_w (Collide +double_4)
	c_hull (. c_w :attach :buoy (c_at 0 0 0) (c_at 0 0 0) (c_ball 1) +type_a)
	c_zone (. c_w :attach :buoy (c_at 0 0 0) (c_at 0 0 0) (c_ball 10) +type_a :t)
	c_rock (. c_w :add (c_at 20 0 0) (c_ball 1) +type_a))
(assert-list-eq "an owner's bodies" (list c_hull c_zone) (. c_w :bodies :buoy))
(assert-eq "never meeting each other" 0 (length (. c_w :pairs)))
(assert-eq "its sensor" :t (. c_w :sensor? c_zone))
(. c_w :move c_rock (c_at 8 0 0))
(assert-eq "a rock come into the zone" (str (list (list c_zone c_rock)))
	(str (map (# (slice %0 0 2)) (. c_w :pairs))))
(. c_w :move c_rock (c_at (/ 3 2) 0 0))
(assert-eq "into the hull too, the zone still met" 2 (length (. c_w :pairs)))
(. c_w :move_owner :buoy (c_at 0 0 50))
(assert-true "the owner moved, its bodies with it"
	(and (c_near (third (. c_w :centre c_hull)) (const (n2d 50))) (c_near (third (. c_w :centre c_zone)) (const (n2d 50)))))
(assert-eq "and the rock left behind, neither met" 0 (length (. c_w :pairs)))
(defq c_other (. c_w :add (c_at 0 15 50) (c_ball 10) +type_a :t))
(assert-eq "two sensors never meet" 0 (length (. c_w :pairs)))
(assert-eq "a ray goes through a sensor" :nil (. c_w :cast (c_at 0 5 45) (c_at 0 0 1) (const (n2d 20))))
(assert-list-eq "a ray meets the hull" (list c_hull) (slice (. c_w :cast (c_at 0 0 30) (c_at 0 0 1) +c_30) 0 1))
(assert-eq "the body met, its owner by the owners" :buoy
	(elem-get (get :owners c_w) (first (. c_w :cast (c_at 0 0 30) (c_at 0 0 1) +c_30))))
(assert-eq "a ray from inside a body meets it at once" c_hull
	(first (. c_w :cast (c_at 0 0 50) (c_at 0 0 1) +c_30)))
(assert-eq "a ray of a size meets a body it passes beside" c_hull
	(first (. c_w :cast (c_at -2 0 30) (c_at 0 0 1) +c_30 (const (n2d 1.5)))))

;what is in a region, all of it or some
(defq c_w (Collide +double_4) c_in (. c_w :add (c_at 2 0 0) (c_ball 1) +type_a) c_edge (. c_w :add (c_at 5 0 0) (c_ball 1) +type_a)
	c_out (. c_w :add (c_at 9 0 0) (c_ball 1) +type_a) c_s (. c_w :add (c_at 1 0 0) (c_ball 1) +type_a :t))
(defq c_found (. c_w :within (c_ball 5) (c_at 0 0 0)))
(assert-list-eq "a ball's, sensors not" (list c_in c_edge) (c_ids c_found))
(assert-list-eq "which are all in it" (list c_in) (filter (# (. c_w :holds? (c_ball 5) (c_at 0 0 0) %0)) (c_ids c_found)))
(assert-list-eq "with sensors" (list c_in c_edge c_s) (c_ids (. c_w :within (c_ball 5) (c_at 0 0 0) :nil :t)))
(assert-list-eq "a box's" (list c_edge c_out) (c_ids (. c_w :within (c_box 3 1 1) (c_at 7 0 0))))
(assert-list-eq "all in a box" (list c_out)
	(filter (# (. c_w :holds? (c_box 3 2 2) (c_at 8 0 0) %0)) (c_ids (. c_w :within (c_box 3 2 2) (c_at 8 0 0)))))
(. c_w :remove c_s)
(assert-list-eq "a sensor gone" (list c_in c_edge) (c_ids (. c_w :within (c_ball 5) (c_at 0 0 0) :nil :t)))
(. c_w :detach :none)
(assert-eq "detaching nothing does nothing" 3 (length (. c_w :within (c_ball 20) (c_at 0 0 0))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; turned boxes, and boxes square to the world
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a box an eighth of a turn about up reaches further across, by its corner
(assert-true "its box square to the world"
	(progn (bind '(ex ey ez) (collide-extent (c_box 1 1 1) c_eighth))
		(and (c_near ex (sqrt +double_2)) (c_near ey +double_1) (c_near ez (sqrt +double_2)))))
(assert-true "a ball by its corner, turned" (collide-meet (c_ball 1) :nil (c_box 1 1 1) c_eighth (doubles (c_d -23 10) +double_0 +double_0)))
(assert-true "not, square" (not (collide-meet (c_ball 1) :nil (c_box 1 1 1) :nil (doubles (c_d -23 10) +double_0 +double_0))))
(assert-true "boxes by a corner, turned"
	(progn (bind '(depth way) (collide-meet (c_box 1 1 1) :nil (c_box 1 1 1) c_eighth (doubles (c_d 22 10) +double_0 +double_0)))
		(and (c_near depth (- (+ +double_1 (sqrt +double_2)) (c_d 22 10))) (c_near (first way) +double_1))))
(assert-true "boxes apart, square" (not (collide-meet (c_box 1 1 1) :nil (c_box 1 1 1) :nil (doubles (c_d 22 10) +double_0 +double_0))))
(assert-true "turned both, still apart" (not (collide-meet (c_box 1 1 1) c_eighth (c_box 1 1 1) c_eighth (doubles (c_d 30 10) +double_0 +double_0))))
;what the meet and the extent of the Lisp they took over gave, exactly,
;for each way a bound may be: so the VP of lib/physics/lisp.vp is held to
;those sums, in that order, each case a name, its inputs, and what it gave.
;A way's 0 may be -0, so each is compared by =
(defq c_v (lambda (x y z) (doubles (c_d x 10) (c_d y 10) (c_d z 10)))
	c_tilt (quat-axis-angle (c_v 6 8 0) (/ +double_pi +double_5))
	c_same (lambda (a b) (every (const =) a b)))
(each (lambda ((name ba qa bb qb d depth way))
		(defq m (collide-meet ba qa bb qb d))
		(assert-true (cat "as it was: " name) (and m (c_same (doubles (first m)) depth) (c_same (second m) way))))
	(list
		(list "balls, into each other" (c_ball 2) :nil (c_ball 1) :nil (c_v 13 7 -4) (doubles (const (str-to-double "1.4702941459221643"))) (doubles (const (str-to-double "0.8498365855987974")) (const (str-to-double "0.4576043153224293")) (const (str-to-double "-0.26148818018424536"))))
		(list "balls, one on the other" (c_ball 1) :nil (c_ball 1) :nil (c_at 0 0 0) (doubles +double_2) (doubles +double_0 +double_1 +double_0))
		(list "a ball by a box" (c_ball 1) :nil (c_box 2 1 3) :nil (c_v 25 3 -11) (doubles +double_1/2) (doubles +double_1 +double_0 +double_0))
		(list "a ball by a turned box" (c_ball 1) :nil (c_box 1 2 1) c_eighth (c_v -21 5 3) (doubles (const (str-to-double "0.2514660742270922"))) (doubles (const (str-to-double "-0.9161728199811223")) +double_0 (const (str-to-double "0.4007834376915268"))))
		(list "a turned box by a ball" (c_box 2 1 1) c_tilt (c_ball 1) :nil (c_v 17 -9 4) (doubles (const (str-to-double "0.5596012228943219"))) (doubles (const (str-to-double "0.4702282018339787")) (const (str-to-double "-0.35267115137548394")) (const (str-to-double "0.8090169943749475"))))
		(list "a ball's centre in a box" (c_ball 1) :nil (c_box 2 1 2) :nil (c_v 5 0 0) (doubles +double_2) (doubles +double_0 +double_-1 +double_0))
		(list "boxes square" (c_box 1 1 1) :nil (c_box 1 2 1) :nil (c_v 15 5 -3) (doubles +double_1/2) (doubles +double_1 +double_0 +double_0))
		(list "boxes, one turned" (c_box 1 1 1) :nil (c_box 1 1 1) c_eighth (c_v 22 0 0) (doubles (const (str-to-double "0.21421356237309475"))) (doubles +double_1 +double_0 +double_0))
		(list "boxes, both turned" (c_box 1 1 2) c_eighth (c_box 2 1 1) c_tilt (c_v 21 6 -3) (doubles (const (str-to-double "1.5818131029593494"))) (doubles (const (str-to-double "0.8777708763999663")) (const (str-to-double "0.09167184270002525")) (const (str-to-double "-0.4702282018339787"))))))
(each (lambda ((name b q f e))
		(assert-true (cat "as it was, its box: " name) (c_same (collide-extent b q f) e)))
	(list
		(list "a ball" (c_ball 2) :nil :nil (doubles +double_2 +double_2 +double_2))
		(list "a box square" (c_box 1 2 3) :nil :nil (doubles +double_1 +double_2 +double_3))
		(list "a box turned" (c_box 1 2 3) c_eighth :nil (doubles (const (str-to-double "2.8284271247461903")) +double_2 (const (str-to-double "2.82842712474619"))))
		(list "a box turned, to a frame" (c_box 1 2 3) c_tilt c_eighth (doubles (const (str-to-double "2.0409676091384377")) (const (str-to-double "3.0121775327764393")) (const (str-to-double "3.6302609364945067"))))
		(list "a box square, to a frame" (c_box 1 2 3) :nil c_tilt (doubles (const (str-to-double "2.4717991673019526")) (const (str-to-double "3.0121775327764393")) (const (str-to-double "3.602621487709789"))))))
(assert-error "a bound of a number not a double" (collide-meet (list :sphere 1) :nil (c_ball 1) :nil (c_at 0 0 0))
	{(collide-meet ba qa bb qb d)})
(assert-error "a turn not of four" (collide-meet (c_ball 1) (doubles +double_1) (c_ball 1) :nil (c_at 0 0 0))
	{(collide-meet ba qa bb qb d)})
(assert-error "a bound of neither length, not a ball nor a box" (collide-extent (list :box +double_1 +double_1) :nil)
	{(collide-extent bound q [frame])})
(assert-true "a ray to a turned box, at its edge"
	(c_near (c_ray (c_box 1 1 1) (c_at 0 0 0) (doubles (c_d 12 10) +double_0 +double_10) (c_at 0 0 -1) +c_100 +double_0 c_eighth)
		(- +double_10 (- (sqrt +double_2) (c_d 12 10)))))

;a cast in pieces of the way, the nearest first: a body many cells off, the
;nearer of two whichever was made first, a box long across the pieces
(defq c_far (Collide +double_4) c_far_b (. c_far :add (c_at 60 0 0) (c_ball 1) +type_a)
	c_far_a (. c_far :add (c_at 30 0 0) (c_ball 1) +type_a))
(assert-list-eq "a cast meets the nearer, cells off" (list c_far_a (const (n2d 29))) (. c_far :cast (c_at 0 0 0) (c_at 1 0 0) +c_100))
(assert-list-eq "past it, the further" (list c_far_b (const (n2d 24))) (. c_far :cast (c_at 35 0 0) (c_at 1 0 0) +c_100))
(defq c_long (Collide +double_4) c_long_a (. c_long :add (c_at 50 0 0) (c_box 50 1 1) +type_a))
(assert-list-eq "a box long across the pieces" (list c_long_a +double_10) (. c_long :cast (c_at -10 0 0) (c_at 1 0 0) +c_100))

;a world of turned boxes, asked their boxes square to it
(defq c_w (Collide +double_4) c_t (. c_w :add (c_at 0 0 0) (c_box 1 1 1) +type_a :nil c_eighth))
(assert-true "a body's box square to the world"
	(progn (bind '(lo hi) (. c_w :aabb c_t)) (and (c_near (first lo) (neg (sqrt +double_2))) (c_near (second hi) +double_1))))
(defq c_u (. c_w :add (doubles (c_d 22 10) +double_0 +double_0) (c_box 1 1 1) +type_a))
(assert-eq "turned, they touch" 1 (length (. c_w :pairs)))
(. c_w :turn c_t :nil)
(assert-eq "square, they do not" 0 (length (. c_w :pairs)))

;a ship of two bodies, turned together
(defq c_w (Collide +double_4) c_hull (. c_w :attach :ship (c_at 0 0 0) (c_at 0 0 0) (c_box 1 1 2) +type_a)
	c_gun (. c_w :attach :ship (c_at 0 0 0) (c_at 0 0 3) (c_ball 1) +type_a))
(. c_w :move_owner :ship (c_at 10 0 0) (quat-axis-angle (doubles +double_0 +double_1 +double_0) (/ +double_pi +double_2)))
(assert-true "its gun turned round with it" (c_near (first (. c_w :centre c_gun)) (const (n2d 13))))
(assert-true "its hull turned" (progn (bind '(lo hi) (. c_w :aabb c_hull)) (c_near (first hi) (const (n2d 12)))))
(assert-true "the box of all of it"
	(progn (bind '(lo hi) (. c_w :aabb_owner :ship)) (and (c_near (first lo) +double_8) (c_near (first hi) (const (n2d 14))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; narrow tests, the app's: yes or no
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;two balls whose bounds meet; one's true shape a cube in it, half size by
;its shape, which the app's test reads: as near the cube as a ball reaches
(defq c_w (Collide +double_4) c_p (. c_w :add (c_at 0 0 0) (c_ball 2) +type_a)
	c_q (. c_w :add (doubles (c_d 25 10) (c_d 25 10) +double_0) (c_ball 2) +type_a)
	c_cubed (lambda (w a b)
		(defq cube (if (. w :shape a) a b) ball (if (= cube a) b a))
		(collide-meet (list :sphere (second (. w :bound ball))) :nil
			(cat (list :box) (. w :shape cube)) :nil
			(. w :apart (. w :centre ball) (. w :centre cube)))))
(assert-eq "the bounds meet" 1 (length (. c_w :pairs)))
(. c_w :narrow c_p c_cubed (list +double_1 +double_1 +double_1))
(assert-eq "its cube does not" 0 (length (. c_w :pairs)))
(assert-eq "its shape kept" 3 (length (. c_w :shape c_p)))
(. c_w :move c_q (doubles (c_d 25 10) +double_0 +double_0))
(assert-eq "nearer, it does" 1 (length (. c_w :pairs)))
(assert-true "the depth the bounds'" (c_near (third (first (. c_w :pairs))) (c_d 15 10)))
(. c_w :narrow c_q (lambda (w a b) :nil))
(assert-eq "the first's test says" 1 (length (. c_w :pairs)))
(. c_w :narrow c_p :nil)
(assert-eq "else the second's" 0 (length (. c_w :pairs)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; spread over calls: each body every so many, the player every one
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;two rocks touching, every 4 calls; the player touching a third, every call
(defq c_w (Collide +double_4))
(. c_w :every_new 4)
(defq c_r1 (. c_w :add (c_at 0 0 0) (c_ball 1) +type_a) c_r2 (. c_w :add (c_at 1 0 0) (c_ball 1) +type_a)
	c_r3 (. c_w :add (c_at 20 0 0) (c_ball 1) +type_a) c_me (. c_w :add (c_at 21 0 0) (c_ball 1) +type_a))
(. c_w :every c_me 1)
(defq c_calls (map (lambda (_) (. c_w :pairs)) (list 0 1 2 3 4 5 6 7)))
(assert-eq "the rocks, once each 4 calls" 2
	(reduce (lambda (n ps) (+ n (length (filter (# (= (first %0) c_r1)) ps)))) c_calls 0))
(assert-eq "the player, every call" 8
	(reduce (lambda (n ps) (+ n (length (filter (# (= (second %0) c_me)) ps)))) c_calls 0))
(assert-eq "the rocks' test stands for 4 calls" 4
	(elem-get (some (# (some (lambda (p) (if (= (first p) c_r1) p)) %0)) c_calls) 4))
(assert-eq "the player's for 1" 1
	(elem-get (first (filter (# (= (second %0) c_me)) (first c_calls))) 4))

;bodies tested every fourth call: two that touch are met the once in a
;round of four, by the one that leads
(defq c_w (Collide +double_4))
(. c_w :every_new 4)
(defq c_r1 (. c_w :add (c_at 0 0 0) (c_ball 1) +type_a) c_r2 (. c_w :add (c_at 1 0 0) (c_ball 1) +type_a))
(defq c_seen (map (lambda (_) (length (. c_w :pairs))) (list 0 1 2 3)))
(assert-eq "met once in a round" 1 (reduce (const +) c_seen 0))
(. c_w :move c_r2 (c_at 9 0 0))
(defq c_seen (map (lambda (_) (length (. c_w :pairs))) (list 0 1 2 3)))
(assert-eq "apart, not met" 0 (reduce (const +) c_seen 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; centres held, moved in place, and a sensor's rate
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq c_w (Collide +double_4) c_p1 (c_at 0 0 0) c_p2 (c_at 30 0 0)
	c_a (. c_w :add c_p1 (c_ball 1) +type_a) c_b (. c_w :add c_p2 (c_ball 1) +type_a))
(elem-set c_p2 0 (c_d 3 2))
(assert-eq "moved in place, its pairs at once" 1 (length (. c_w :pairs)))
(. c_w :refile)
(assert-list-eq "refiled, a region finds it" (list c_b) (c_ids (. c_w :near (c_at 2 0 0) (c_d 1 10))))
(assert-true "the centre held, not a copy" (eql (. c_w :centre c_b) c_p2))

;a rock and its pull, a wide sensor of the same owner on its centre, every
;6 calls, the rocks every 2: the sensor's pairs at its own rate
(defq c_w (Collide +double_4) c_at1 (c_at 0 0 0))
(. c_w :every_new 2)
(defq c_rock (. c_w :attach 0 c_at1 :nil (c_ball 1) +type_a) c_zone (. c_w :attach 0 c_at1 :nil (c_ball 20) +type_a :t)
	c_other (. c_w :add (c_at 10 0 0) (c_ball 1) +type_a))
(. c_w :every c_zone 6)
(defq c_calls (map (lambda (_) (. c_w :pairs)) (list 0 1 2 3 4 5)))
(assert-eq "the zone met once in its 6" 1 (reduce (lambda (n ps) (+ n (length ps))) c_calls 0))
(assert-eq "standing for 6" 6 (elem-get (some (# (if (nempty? %0) (first %0))) c_calls) 4))
(assert-true "its centre the rock's" (eql (. c_w :centre c_zone) (. c_w :centre c_rock)))

;a type and a mask: two bodies meet if each is of a type the other's mask
;has, a sense meets what its mask has and is met by nothing; a body that
;meets only its own type passes the other by. No type, or 0, is refused,
;and a look for 0
(defq c_w (Collide +double_4)
	c_m_own (. c_w :add (c_at 0 0 0) (c_ball 1) +type_a :nil :nil +type_a)
	c_m_shy (. c_w :add (c_at 1 0 0) (c_ball 1) +type_b :nil :nil +type_b)
	c_m_any (. c_w :add (c_at 0 1 0) (c_ball 1) +type_a)
	c_m_sense (. c_w :add (c_at 0 0 1) (c_ball 1) +type_b :t :nil +type_a))
(assert-list-eq "each of a type the other's mask has, a sense's alone"
	(list (+ (* c_m_own 10) c_m_any) (+ (* c_m_own 10) c_m_sense) (+ (* c_m_any 10) c_m_sense))
	(sort (map (lambda ((a b &ignore)) (+ (* a 10) b)) (. c_w :pairs)) (const -)))
(assert-error "a body of no type" (. c_w :add (c_at 5 5 5) (c_ball 1) :nil) {a type or a mask})
(assert-error "a body of type 0" (. c_w :add (c_at 5 5 5) (c_ball 1) 0) {a type or a mask})
(assert-error "a body of mask 0" (. c_w :add (c_at 5 5 5) (c_ball 1) +type_a :nil :nil 0) {a type or a mask})
(assert-error "a look for 0" (. c_w :near (c_at 0 0 0) +double_5 0) {a type or a mask})

;;;;;;;;;;;;;;;;;;;;;;;
; the pairs, as every pair asked
;;;;;;;;;;;;;;;;;;;;;;;

;the native of the pairs, the sweep, the leaders and the bounds met all in
;VP, lets go of none that touch: a world that wraps, of balls of many sizes, boxes square
;and turned, sensors, bodies met every few calls and big ones, its pairs of
;many calls the same as those every pair of bodies asked gives, each its
;leader due, of those whose masks share a bit, not both sensors, by their
;bounds. The world's size and its cell, how many bodies, and their sizes
(defq +c_side (n2d 100) +c_cell (n2d 8) +c_bodies 200 +c_least (n2d 0.5) +c_most (n2d 4) +c_big (n2d 9))

(defun c-meet? (w a b)
	; (c-meet? w a b) -> :t | :nil
	;each of a type the other's mask has, a sense's alone
	(defq types (get :types w) masks (get :masks w) sensors (get :sensors w))
	(and (or (elem-get sensors b) (bits? (elem-get types b) (elem-get masks a)))
		(or (elem-get sensors a) (bits? (elem-get types a) (elem-get masks b)))))

;the rule of the sweep, as the ranks hold it: is a body tested this call,
;staggered by its number; and does a lead a pair with b, its being due
;testing it: a sensor, as often as it asks; else the one tested more
;often; else a big one; else the less
(defun c-due? (w id)
	(= (% (+ (get :call w) id) (elem-get (get :everys w) id)) 0))

(defun c-leads? (w a b)
	(defq sa (elem-get (get :sensors w) a) sb (elem-get (get :sensors w) b)
		ea (elem-get (get :everys w) a) eb (elem-get (get :everys w) b)
		ba (. w :big? a) bb (. w :big? b))
	(cond
		((nql sa sb) sa)
		((/= ea eb) (< ea eb))
		((nql ba bb) ba)
		((< a b))))

(defun c-pairs-by-hand (w)
	; (c-pairs-by-hand w) -> ((a b depth way stands) ...)
	(defq out (list) call (get :call w) centres (get :centres w) everys (get :everys w) wrap (get :wrap w))
	(each (lambda (ca)
			(defq a (!))
			(and ca (c-due? w a)
				(each (lambda (cb)
						(defq b (!))
						(and cb (/= a b) (c-leads? w a b)
							(c-meet? w a b)
							(nand (elem-get (get :sensors w) a) (elem-get (get :sensors w) b))
							(defq lo (min a b) hi (max a b)
								m (collide-meet (elem-get (get :bounds w) lo) (elem-get (get :turns w) lo)
									(elem-get (get :bounds w) hi) (elem-get (get :turns w) hi)
									(collide-near-of (nums-sub (elem-get centres hi) (elem-get centres lo)) wrap)))
							(push out (cat (list lo hi) m (list (elem-get everys a))))))
					centres)))
		centres)
	(def w :call (inc call))
	out)

(defq r (lambda (k) (abs (sin (n2d (* k 7919))))))
(defun c-fill (w)
	; (c-fill w) -> w
	(each! (lambda ()
			(defq i (!) at (doubles (* +c_side (r i)) (* +c_side (r (+ i 1000))) (* +c_side (r (+ i 2000))))
				size (+ +c_least (* (- +c_most +c_least) (r (+ i 3000)))))
			(defq id (. w :add at
				(cond
					((= (% i 17) 0) (list :sphere +c_big))
					((= (% i 5) 0) (list :box size (* size (r (+ i 4000))) size))
					((list :sphere size)))
				(if (= (% i 11) 0) +type_b +type_a) (= (% i 13) 0) (if (= (% i 7) 0) c_eighth)
				(if (= (% i 23) 0) +type_b -1)))
			(if (= (% i 3) 0) (. w :every id 2))
			(if (= (% i 19) 0) (. w :every id 3)))
		'() 0 +c_bodies)
	w)
(defun c-pairs-same (w calls)
	; (c-pairs-same w calls) -> :t | :nil
	;the pairs of so many calls, each the same as every pair asked
	(every (lambda (_)
			(defq mine (c_sorted (. w :pairs)))
			(def w :call (dec (get :call w)))
			(and (nempty? mine) (eql (str mine) (str (c_sorted (c-pairs-by-hand w))))))
		calls))
(defq c_w (c-fill (Collide +c_cell (doubles +c_side +c_side +c_side)))
	c_sorted (lambda (ps) (sort (map (# (str (slice %0 0 3) (elem-get %0 4))) ps) (const cmp))))
(assert-true "the pairs of six calls, every pair asked" (c-pairs-same c_w (list 0 1 2 3 4 5)))
;the sweep is by the grid of the broad phase: a world that wraps every
;way has a slot of its table a cell, one that does not has its cells
;hashed to the slots, and one of cells so big that every body is wide
;sweeps as with no grid
(assert-true "a world that wraps no way, its cells hashed"
	(c-pairs-same (c-fill (Collide +c_cell (doubles +double_0 +double_0 +double_0))) (list 0 1 2)))
(assert-true "one that wraps one way" (c-pairs-same (c-fill (Collide +c_cell (doubles +c_side +double_0 +double_0))) (list 0 1 2)))
(assert-true "one of cells a tenth of a body, all its bodies wide"
	(c-pairs-same (c-fill (Collide (/ +c_least +double_10) (doubles +c_side +c_side +c_side))) (list 0 1 2)))
(assert-true "one of a single cell" (c-pairs-same (c-fill (Collide +c_side (doubles +c_side +c_side +c_side))) (list 0 1 2)))
(defq c_ranks (get :flat_ranks c_w))
(assert-true "the ranks lead as the rule has it, every pair"
	(every (lambda (_)
			(defq a (!))
			(every (lambda (_)
					(defq b (!))
					(or (= a b) (eql (c-leads? c_w a b) (< (elem-get c_ranks a) (elem-get c_ranks b)))))
				c_ranks))
		c_ranks))

;the broad phase, a grid of cells, all in VP: a body is filed in every
;cell its box covers, so a look finds it from any of them, once; one that
;covers too many is with the wide ones, found by every look; one made or
;moved since the grid was made is fresh, found as it is, till there are
;too many, then the grid is made again; one gone is not found
(defq c_h (Collide +double_10 (c_at 200 200 200))
	c_long (. c_h :add (c_at 50 50 50) (list :box (const (n2d 22)) +double_1 +double_1) +type_a)
	c_dot (. c_h :add (c_at 120 120 120) (list :sphere +double_1) +type_a)
	c_vast (. c_h :add (c_at 100 100 100) (list :sphere (const (n2d 80))) +type_a)
	c_pull (. c_h :add (c_at 100 100 100) (list :sphere (const (n2d 80))) +type_a :t)
	+c_fresh_many 100)
(defun c-cands (p r)
	; (c-cands p r) -> nums
	;what the broad phase gives of a box round a place, as the grid is
	(collide-look (get :broad c_h) p (doubles r r r) (get :flat_ranks c_h) (get :fresh c_h) (nums)))
(defun c-near (p r)
	; (c-near p r) -> (id ...)
	(map (const first) (. c_h :near p r)))
(assert-true "found by a look at its far end, a cell from its middle" (find c_long (c-near (c_at 71 50 50) +double_1)))
(assert-true "a body in every cell it covers, more than one"
	(> (length (filter (# (= %0 c_long)) (elem-get (get :broad c_h) +grid_items))) 1))
(assert-eq "and given once, though it is in many of the cells looked in" 1
	(length (filter (# (= %0 c_long)) (c-cands (c_at 50 50 50) +c_30))))
(assert-true "one that covers too many cells with the wide ones, a sense too, in no cell"
	(and (find c_vast (elem-get (get :broad c_h) +grid_wide)) (find c_pull (elem-get (get :broad c_h) +grid_wide))
		(not (find c_vast (elem-get (get :broad c_h) +grid_items)))))
(assert-true "the wide one found by a look anywhere in it" (find c_vast (c-near (c_at 150 100 100) +double_1)))
(assert-true "a sense passed over by a look"
	(not (find c_pull (map (const first) (. c_h :within (c_ball 1) (c_at 150 100 100))))))
(assert-true "unless senses are asked for"
	(find c_pull (map (const first) (. c_h :within (c_ball 1) (c_at 150 100 100) :nil :t))))
(assert-true "a look that covers more cells than there are bodies, all of them"
	(eql (str (c-cands (c_at 100 100 100) (const (n2d 90)))) (str (nums c_long c_dot c_vast c_pull))))
;one moved is fresh: found where it is now, the grid as it was
(defq c_was (cat (elem-get (get :broad c_h) +grid_items)))
(. c_h :move c_dot (c_at 150 120 120))
(assert-true "one moved, fresh" (find c_dot (get :fresh c_h)))
(assert-true "found where it is" (find c_dot (c-near (c_at 150 120 120) +double_1/2)))
(assert-true "not where it was" (not (find c_dot (c-near (c_at 120 120 120) +double_1/2))))
(assert-true "the grid not made again for it" (eql (elem-get (get :broad c_h) +grid_items) c_was))
(defq c_new (. c_h :add (c_at 20 20 180) (c_ball 1) +type_a))
(assert-true "one made, found" (find c_new (c-near (c_at 20 20 180) +double_1/2)))
;bodies moved in place, (:refile): the grid made again by the next look
(. c_h :refile)
(assert-true "after a refile the next look makes the grid again, none fresh"
	(and (find c_dot (c-near (c_at 150 120 120) +double_1/2)) (empty? (get :fresh c_h))
		(nql (elem-get (get :broad c_h) +grid_items) c_was)))
(. c_h :remove c_new)
(assert-true "one gone, not found, though the grid has it yet" (not (find c_new (c-near (c_at 20 20 180) +double_1/2))))
(assert-true "nor given by the broad phase" (not (find c_new (c-cands (c_at 20 20 180) +double_1))))
;too many fresh and the grid is old
(defq c_many (map (lambda (_) (. c_h :add (c_at 20 20 180) (c_ball 1) +type_a)) (str-alloc +c_fresh_many)))
(assert-true "more made than a look takes as fresh, the grid old" (get :dirty c_h))
(assert-eq "all found, each once" +c_fresh_many (length (c-near (c_at 20 20 180) +double_1/2)))
(assert-true "the grid made again" (and (not (get :dirty c_h)) (empty? (get :fresh c_h))))
(each (# (. c_h :remove %0)) c_many)
;the natives of the grid check what they are given
(defq c_grid (get :broad c_h) c_look_sig {(collide-look grid p half ranks fresh cands)} c_file_sig {(collide-file grid centres sizes ranks)}
	c_three (doubles +double_1 +double_1 +double_1))
(defun c-grid (i v)
	; (c-grid i v) -> grid
	;the grid with one of its nine another
	(defq g (cat c_grid))
	(elem-set g i v)
	g)
(assert-error "a grid of eight" (collide-look (slice c_grid 0 -2) c_three c_three (get :flat_ranks c_h) (nums) (nums)) c_look_sig)
(assert-error "a cell of 0" (collide-look (c-grid +grid_cell (doubles +double_0)) c_three c_three (get :flat_ranks c_h) (nums) (nums)) c_look_sig)
(assert-error "dims of five" (collide-look (c-grid +grid_dims (nums 20 20 20 8000 125)) c_three c_three (get :flat_ranks c_h) (nums) (nums)) c_look_sig)
(assert-error "slots that are neither the cells nor a power of two"
	(collide-look (c-grid +grid_dims (nums 20 20 20 7999 125 0 +grid_holds_all)) c_three c_three (get :flat_ranks c_h) (nums) (nums)) c_look_sig)
(assert-error "a grid not made, its starts not one more than the slots"
	(collide-look (c-grid +grid_starts (nums)) c_three c_three (get :flat_ranks c_h) (nums) (nums)) c_look_sig)
(assert-error "a place of two numbers" (collide-look c_grid (doubles +double_1 +double_1) c_three (get :flat_ranks c_h) (nums) (nums)) c_look_sig)
(assert-true "a fresh body there is not, passed over: the wide ones alone"
	(eql (str (collide-look c_grid (c_at 20 20 180) c_three (get :flat_ranks c_h) (nums -1 99999) (nums)))
		(str (nums c_vast c_pull))))
(assert-error "centres not three a body" (collide-file (cat c_grid) (doubles +double_1) (get :flat_sizes c_h) (get :flat_ranks c_h)) c_file_sig)
(assert-error "a grid whose flags are a list"
	(collide-file (c-grid +grid_flags (list)) (apply (const cat) (get :flat_centres c_h)) (get :flat_sizes c_h) (get :flat_ranks c_h)) c_file_sig)

;what an eye sees, a view, one call in VP after the broad phase,
;collide-view: of the world of the pairs above, round as it is, those
;any of which is no further than far and not out past any side, each as
;far as it reaches, the same as every body asked; the way to each the
;world's own; a far of 0 no limit; a mask, senses, and a box given
(defun c-unit (v) (nums-scale v (recip (sqrt (nums-dot v v)))))
(defq +c_view_far (n2d 40) c_eye (c_at 13 77 41) c_fwd (c-unit (c_at 1 2 -1)) c_up (c-unit (c_at 2 -1 0))
	c_right (doubles (- (* (second c_fwd) (third c_up)) (* (third c_fwd) (second c_up)))
		(- (* (third c_fwd) (first c_up)) (* (first c_fwd) (third c_up)))
		(- (* (first c_fwd) (second c_up)) (* (second c_fwd) (first c_up))))
	c_sides (map (# (c-unit (nums-add c_fwd %0)))
		(list c_right (nums-scale c_right +double_-1) c_up (nums-scale c_up +double_-1)))
	c_sides_flat (apply (const cat) c_sides))
(defun c-sorted (ids)
	; (c-sorted ids) -> (id ...)
	(sort (map (const identity) ids) (const -)))
(defun c-reach (w id)
	; (c-reach w id) -> double
	(defq bound (elem-get (get :bounds w) id))
	(if (eql (first bound) :sphere) (second bound) (sqrt (nums-dot (defq h (apply (const doubles) (rest bound))) h))))
(defun c-view-by-hand (w far mask senses)
	; (c-view-by-hand w far mask senses) -> ((id way) ...)
	(defq out (list))
	(each (lambda (c)
			(defq id (!))
			(and c (or senses (not (elem-get (get :sensors w) id)))
				(bits? mask (elem-get (get :types w) id))
				(defq r (collide-near-of (nums-sub c c_eye) (get :wrap w)) reach (c-reach w id) d (sqrt (nums-dot r r)))
				(or (<= far +double_0) (< (- d reach) far))
				(every (# (> (nums-dot r %0) (neg reach))) c_sides)
				(push out (list id r))))
		(get :centres w))
	out)
(defun c-view-same (w far mask senses)
	; (c-view-same w far mask senses) -> :t | :nil
	(defq mine (. w :view c_eye c_sides_flat far mask senses) ways (. w :ways) hand (c-view-by-hand w far mask senses))
	(and (nempty? hand) (eql (str (c-sorted mine)) (str (map (const first) hand)))
		(= (length ways) (* 4 (length mine)))
		(every (lambda ((id r))
				(defq at (* 4 (find id mine)) way (slice ways at (+ at 3)))
				(and (< (nums-dot (defq e (nums-sub way r)) e) +c_eps)
					(< (abs (- (elem-get ways (+ at 3)) (sqrt (nums-dot r r)))) +c_eps)))
			hand)))
(assert-true "a view, every body asked" (c-view-same c_w +c_view_far -1 :nil))
(assert-true "of a mask" (c-view-same c_w +c_view_far +type_a :nil))
(assert-true "of another, as far as the world goes" (c-view-same c_w +double_0 +type_b :nil))
(assert-true "with the senses" (c-view-same c_w +c_view_far -1 :t))
(assert-true "a far of 0, as far as the world goes" (c-view-same c_w +double_0 -1 :nil))
(assert-true "more seen with the senses than without"
	(> (length (cat (. c_w :view c_eye c_sides_flat +c_view_far -1 :t))) (length (cat (. c_w :view c_eye c_sides_flat +c_view_far)))))
(assert-true "no sides, all within far, as a look of a ball of it has them"
	(eql (str (c-sorted (. c_w :view c_eye (doubles) +c_view_far)))
		(str (c_ids (. c_w :near c_eye +c_view_far)))))
(assert-true "a box given that all it sees is in, the same"
	(eql (str (c-sorted (. c_w :view c_eye c_sides_flat +c_view_far -1 :nil :nil c_eye (doubles +c_side +c_side +c_side))))
		(str (c-sorted (. c_w :view c_eye c_sides_flat +c_view_far)))))
(assert-true "the things of the bodies, if given their numbers"
	(eql (str (map (const identity) (. c_w :view c_eye c_sides_flat +c_view_far -1 :nil (get :flat_ranks c_w))))
		(str (map (# (elem-get (get :flat_ranks c_w) %0)) (. c_w :view c_eye c_sides_flat +c_view_far)))))
(defq c_view_sig {(collide-view cands eye sides far mask senses centres reaches halfs ranks types wrap things out ways)})
(defun c-view (cands eye sides)
	(collide-view cands eye sides +c_view_far -1 :nil (get :flat_centres c_w) (get :flat_reaches c_w) (get :flat_halfs c_w)
		(get :flat_ranks c_w) (get :flat_types c_w) (get :wrap c_w) :nil (nums) (doubles)))
(assert-error "sides of four numbers" (c-view (nums 0) c_eye (doubles +double_1 +double_0 +double_0 +double_0)) c_view_sig)
(assert-error "an eye of two" (c-view (nums 0) (doubles +double_1 +double_1) c_sides_flat) c_view_sig)
(assert-error "a body there is not" (c-view (nums 99999) c_eye c_sides_flat) c_view_sig)
(assert-error "nor one under 0" (c-view (nums -1) c_eye c_sides_flat) c_view_sig)

;what a sense has in it kept, (:keep): the sweep empties and fills its
;nums as it is due, the bodies it meets; its pairs listed all the same,
;in a world of no kinds
(defq c_k (Collide +double_4) c_ka (. c_k :add (c_at 0 0 0) (c_ball 1) +type_a) c_kb (. c_k :add (c_at 30 0 0) (c_ball 1) +type_a)
	c_ks (. c_k :add (c_at 1 0 0) (c_ball 5) +type_a :t) c_kept (. c_k :keep c_ks) c_kp (. c_k :pairs))
(assert-true "the body in a sense kept by the sweep" (eql (str c_kept) (str (nums c_ka))))
(assert-eq "its pair listed all the same" 1 (length c_kp))
(. c_k :move c_kb (c_at 3 0 0))
(. c_k :pairs)
(assert-true "another come into it, both" (eql (str (c-sorted c_kept)) (str (list c_ka c_kb))))
(. c_k :remove c_ka)
(. c_k :pairs)
(assert-true "one gone, the other" (eql (str c_kept) (str (nums c_kb))))
(assert-true "asked again, the same nums" (eql (str (. c_k :keep c_ks)) (str c_kept)))
;looked at every second call, kept as of its last look
(. c_k :every c_ks 2)
(. c_k :move c_kb (c_at 30 0 0))
(defq c_kept_calls (map (lambda (_) (. c_k :pairs) (length c_kept)) (list 0 1)))
(assert-true "one that looks every second call: as it was till it is due, then as it is"
	(and (find 1 c_kept_calls) (= (length c_kept) 0)))
(assert-error "kept that is no list"
	(collide-pairs (get :flat c_k) (get :flat_sizes c_k) (get :flat_reaches c_k) (get :flat_ranks c_k) (get :wrap c_k) 0
		(get :flat_types c_k) (get :flat_owners c_k) (get :flat_halfs c_k) (get :flat_turns c_k) (get :flat_turned c_k)
		(get :hits c_k) (nums) 0 (nums) (list) (nums) (get :broad c_k) (nums) :nil :nil (get :flat_masks c_k) :nil :nil)
	{(collide-pairs centres sizes reaches ranks wrap call types owners halfs turns turned hits kinds nk routes gathers things grid kept block movers masks still boxes)})
(assert-error "no grid, there is no sweep without one"
	(collide-pairs (get :flat c_k) (get :flat_sizes c_k) (get :flat_reaches c_k) (get :flat_ranks c_k) (get :wrap c_k) 0
		(get :flat_types c_k) (get :flat_owners c_k) (get :flat_halfs c_k) (get :flat_turns c_k) (get :flat_turned c_k)
		(get :hits c_k) (nums) 0 (nums) (list) (nums) :nil :nil :nil :nil (get :flat_masks c_k) :nil :nil)
	{(collide-pairs centres sizes reaches ranks wrap call types owners halfs turns turned hits kinds nk routes gathers things grid kept block movers masks still boxes)})

;a look is one call in VP, collide-within: what Lisp gives it checked
(defun c-look (cands p)
	(collide-within cands (c_ball 5) :nil (doubles +double_5 +double_5 +double_5) p -1 :nil
		(get :flat_centres c_h) (get :flat_sizes c_h) (get :flat_reaches c_h) (get :flat_ranks c_h)
		(get :flat_types c_h) (get :flat_halfs c_h) (get :flat_turns c_h) (get :flat_turned c_h) (get :wrap c_h)))
(defq c_sig {(collide-within cands region turn extent p mask senses centres sizes reaches ranks types halfs turns turned wrap)})
(assert-true "the bodies given it, those the region meets" (eql (str (map (const first) (c-look (nums c_long c_dot) (c_at 50 50 50)))) (str (list c_long))))
(assert-error "a place of two numbers" (c-look (nums c_long) (doubles +double_1 +double_1)) c_sig)
(assert-error "a body there is not" (c-look (nums c_long 99999) (c_at 50 50 50)) c_sig)
(assert-error "nor one under 0" (c-look (nums -1) (c_at 50 50 50)) c_sig)
(assert-true "a look of no bodies at all, nothing" (empty? (. (Collide +double_10) :near (c_at 0 0 0) +double_5)))
