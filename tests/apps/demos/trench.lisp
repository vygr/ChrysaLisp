(report-header "Trench: the ring and its trench of a seed, closed round, the same every time, its spokes fitted to it")

(import "apps/demos/trench/ring.inc")
(import "lib/mesh/sweep.inc")

(defq tt_seed (rnd-name-seed "first light") tt_tiny (/ +double_1 (const (n2d 1000000))))

;the trench meets itself after a lap: the frame at the lap's end is the
;frame at its start
(bind '(tt_o0 tt_w0 tt_u0 tt_x0) (ring-frame +double_0))
(bind '(tt_o1 tt_w1 tt_u1 tt_x1) (ring-frame +ring_round))
(assert-true "the lap closes, its place" (< (vec-length (nums-sub tt_o0 tt_o1)) tt_tiny))
(assert-true "the lap closes, its way" (< (vec-length (nums-sub tt_w0 tt_w1)) tt_tiny))
;a frame is square: its way, up and across each of length 1, across up
(assert-true "a frame's ways are square" (and (< (abs (nums-dot tt_w0 tt_u0)) tt_tiny) (< (abs (nums-dot tt_w0 tt_x0)) tt_tiny)
	(< (abs (- (vec-length tt_x0) +double_1)) tt_tiny)))

;a chunk is the same however often it is made, by any child
(defq tt_a (ring-chunk tt_seed 5) tt_b (ring-chunk tt_seed 5))
(assert-true "a chunk made twice is the same" (and (= (length tt_a) (length tt_b)) (every (const =) tt_a tt_b)))
(assert-true "a chunk has triangles" (and (> (length tt_a) 0) (= (% (length tt_a) 30) 0)))

;the section goes counter clockwise everywhere round the ring, as the
;sweep wants it, and has the same number of points
(defq tt_bad 0 tt_points (length (ring-section tt_seed 0)))
(each! (lambda ()
		(defq sec (ring-section tt_seed (* (!) 37)))
		(unless (and (> (sweep-area sec) +double_0) (= (length sec) tt_points)) (++ tt_bad)))
	'() 0 330)
(assert-eq "the section counter clockwise, all round" 0 tt_bad)

;the spokes stand in the middle of their chunks, every so many round, and
;each has two braces, its slot between them in the trench, and its beam
;over the lip, out of the trench
(defq tt_braces (ring-braces tt_seed))
(assert-eq "three crossings a spoke" (* 3 +spokes) (length tt_braces))
(assert-eq "two braces inside the trench a spoke" (* 2 +spokes)
	(length (filter (lambda ((& top bottom &ignore)) (and (> top +double_0) (< bottom +trench_deep) (< top bottom))) tt_braces)))
(assert-eq "a beam over the lip a spoke" +spokes
	(length (filter (lambda ((at top bottom &ignore)) (and (< top bottom) (<= bottom +double_0))) tt_braces)))
(assert-true "a brace spans the trench, past both walls"
	(every (lambda ((& & & from to)) (and (< from (neg (* +trench_wide +double_1/2))) (> to (* +trench_wide +double_1/2)))) tt_braces))

;the juts round the ring, each out of one wall, in it past where any wall
;is set back, and part way across, a third of the trench left beside it
(defq tt_juts (list) tt_half (* +trench_wide +double_1/2))
(each! (lambda () (each (lambda (f) (if (eql (first f) :jut) (push tt_juts f))) (ring-furniture tt_seed (!))))
	'() 0 +ring_chunks)
(assert-true "juts round the ring" (> (length tt_juts) 10))
(assert-true "a jut is out of one wall and part way across"
	(every (lambda ((& & top bottom from to))
			(and (< top bottom) (< from to)
				(or (and (> to (+ tt_half +double_6)) (> (+ from tt_half) (/ +trench_wide +double_3)))
					(and (< from (neg (+ tt_half +double_6))) (< (- to tt_half) (neg (/ +trench_wide +double_3)))))))
		tt_juts))
(assert-true "juts out of both walls"
	(and (some (lambda ((& & & & & to)) (> to tt_half)) tt_juts) (some (lambda ((& & & & from &ignore)) (< from (neg tt_half))) tt_juts)))

;the pillars, each in the trench, from over the lip to the floor
(defq tt_pillars (list))
(each! (lambda () (each (lambda (f) (if (eql (first f) :pillar) (push tt_pillars f))) (ring-furniture tt_seed (!))))
	'() 0 +ring_chunks)
(assert-true "pillars round the ring" (> (length tt_pillars) 5))
(assert-true "a pillar stands in the trench, room either side"
	(every (lambda ((& & top bottom from to))
			(and (< top +double_0) (= bottom +trench_deep) (< (neg tt_half) from to tt_half)
				(> (+ from tt_half) +double_8) (> (- tt_half to) +double_8)))
		tt_pillars))

;the turrets of each level, easy, normal and hard: more as it is harder,
;clusters of three only hard
(defq tt_levels (map (lambda (level) (ring-turrets tt_seed level)) '(0 1 2)))
(assert-true "more turrets as the level is harder"
	(< (length (first tt_levels)) (length (second tt_levels)) (length (third tt_levels))))
(defq tt_most 0)
(each (lambda (level)
		(each! (lambda () (setq tt_most (max tt_most (ring-turret-count level (/ (n2d (!)) (const (n2d 100))))))) '() 0 100))
	'(0 1))
(assert-eq "three to a chunk only hard" 2 tt_most)
(assert-eq "three to a chunk hard" 3 (ring-turret-count 2 +double_0))

(assert-true "a spoke stands where its chunk is"
	(= (n2i (/ (ring-spoke-along 3) +chunk_long)) (+ (* 3 (/ +ring_chunks +spokes)) (/ +ring_chunks (* 2 +spokes)))))

;a line from a place 19 down in the trench meets the floor 16 under it,
;a wall half the trench's width across, and up through the mouth, past the
;ring's axis, the floor of the trench on the far side
(bind '(tt_ho tt_hw tt_hu tt_hx) (ring-frame (const (n2d 1000))))
(defq tt_hp (nums-add tt_ho (nums-scale tt_hu (const (n2d -19)))) tt_near (const (n2d 0.0001)) +tt_far (n2d 100000))
(assert-true "a line down meets the floor"
	(< (abs (- (ring-hit tt_hp (nums-scale tt_hu +double_-1) +tt_far) (const (n2d 16)))) tt_near))
(assert-true "a line across meets a wall"
	(< (abs (- (ring-hit tt_hp tt_hx +tt_far) (* +trench_wide +double_1/2))) tt_near))
(assert-true "a line up meets the far side's floor"
	(< (abs (- (ring-hit tt_hp tt_hu +tt_far) (+ (* +double_2 +ring_radius) (const (n2d 54))))) (const (n2d 0.001))))
(assert-eq "a line that meets nothing goes as far as it is let" (const (n2d 50)) (ring-hit tt_hp tt_hu (const (n2d 50))))

;the sun of the trench's frame, of length 1, up out of the trench
(defq tt_sun (ring-sun tt_seed))
(assert-true "the sun's way of length 1" (< (abs (- (vec-length tt_sun) +double_1)) tt_tiny))
(assert-true "the sun above" (> (second tt_sun) +double_0))

(undef (env) 'tt_seed 'tt_tiny 'tt_o0 'tt_w0 'tt_u0 'tt_x0 'tt_o1 'tt_w1 'tt_u1 'tt_x1 'tt_a 'tt_b
	'tt_bad 'tt_points 'tt_braces 'tt_sun 'tt_ho 'tt_hw 'tt_hu 'tt_hx 'tt_hp 'tt_near)
