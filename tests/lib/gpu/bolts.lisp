(report-header "GPU: bolts and missiles of any sides, spun either way, how they fly, and their light")

(import "lib/gpu/bolts.inc")
(import "lib/gpu/lights.inc")

(defq +tb_little (n2d 0.0001) +tb_speed (n2d 50) tb_0 (doubles +double_0 +double_0 +double_0) tb_way (vec-norm (doubles +double_1 +double_2 +double_-3)))

(defun tb-tris (verts)
	;each triangle's three corners and the normal it gives
	(map (lambda (tri) (list (slice tri 0 3) (slice tri 7 10) (slice tri 14 17) (slice tri 4 7)))
		(partition (nums-convert verts (doubles)) 21)))

(defun tb-wrong (tris)
	;how many are wound clockwise, or have a normal not out of the solid
	(length (filter (lambda ((a b c n))
			(defq mid (nums-add a (nums-add b c)))
			(elem-set mid 2 (+ (third mid) (const (n2d 1.5))))
			(or (<= (nums-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) n) +double_0) (< (nums-dot n mid) +double_0)))
		tris)))

(defun tb-near? (a b)
	(< (vec-dist a b) +tb_little))

(assert-eq "a bolt is a box" 12 (length (tb-tris (bolt-verts))))
(assert-eq "a bolt of three sides" 8 (length (tb-tris (bolt-verts 3))))
(assert-eq "a bolt of six sides" 20 (length (tb-tris (bolt-verts 6))))
(assert-eq "a missile has six sides" 36 (length (tb-tris (missile-verts))))
(assert-eq "a missile of four sides" 24 (length (tb-tris (missile-verts 4))))
(each (lambda (verts) (assert-eq "every face wound and out" 0 (tb-wrong (tb-tris verts))))
	(list (bolt-verts) (bolt-verts 3) (bolt-verts 6) (missile-verts) (missile-verts 3) (missile-verts 8)))

(defun tb-axes (angle)
	;a bolt's axes, the columns of its matrix, 2 wide and 4 long so its
	;side is 1
	(defq m (second (first (second (bolt-draw 1 :nil tb_0 (doubles +double_3 +double_1 +double_2) tb_way +double_2 +double_4
			tb_way +bolt_files angle)))))
	(map (lambda (i) (doubles (elem-get m i) (elem-get m (+ i 4)) (elem-get m (+ i 8)))) '(0 1 2 3)))

(each (lambda (angle)
		(bind '(x y z at) (tb-axes angle))
		(assert-true "along its way, as long as asked" (tb-near? z (nums-scale tb_way +double_4)))
		(assert-true "its head where it is" (tb-near? at (doubles +double_3 +double_1 +double_2)))
		(assert-true "right handed, so not inside out" (tb-near? (vec-cross-3d x y) tb_way)))
	(list :nil +double_0 +double_1 +double_-1))

;spun by a little either way, its side goes toward its up or from it, up
;a quarter turn clockwise of it seen from behind
(bind '(side up &ignore) (tb-axes +double_0))
(assert-true "clockwise for more than 0" (> (nums-dot (first (tb-axes +double_1/10)) up) +double_0))
(assert-true "the other way for less" (< (nums-dot (first (tb-axes (neg +double_1/10))) up) +double_0))

(defun tb-tip (&optional tip)
	(second (third (third (bolt-draw 1 :nil tb_0 tb_way tb_way +double_1 +double_1 tb_way +bolt_files +double_0 tip)))))

(assert-true "hot at its head" (= (tb-tip) +double_1))
(assert-true "a missile at its tail" (= (tb-tip +double_-1) +double_-1))

;a flight straight or lobbed, landing where it is sent as long as it takes
(defq tb_from (doubles +double_1 +double_2 +double_3) tb_to (const (doubles (n2d 60) +double_5 (n2d -80))) tb_pull (const (doubles +double_0 (n2d -30) +double_0)))
(defun tb-lands (pull far)
	(bind '(vel took) (arc-to tb_from tb_to +tb_speed pull far))
	(assert-true "it begins where it was" (tb-near? (arc-at tb_from vel pull +double_0) tb_from))
	(assert-true "and lands where it is sent" (tb-near? (arc-at tb_from vel pull took) tb_to))
	(list vel took (arc-at tb_from vel pull (* took +double_1/2))))
(defq tb_mid (nums-scale (nums-add tb_from tb_to) +double_1/2))
(bind '(vel took half) (tb-lands :nil :nil))
(assert-true "straight at its speed" (< (abs (- (vec-length vel) +tb_speed)) +tb_little))
(assert-true "straight through the middle" (tb-near? half tb_mid))
(bind '(vel lob_took half) (tb-lands tb_pull :nil))
(assert-true "lobbed takes as long" (< (abs (- took lob_took)) +tb_little))
(assert-true "lobbed is over the middle" (> (- (second half) (second tb_mid)) +double_5))
(assert-true "slowing up and down as it goes" (tb-near? (arc-vel vel tb_pull +double_1) (nums-add vel tb_pull)))
(bind '(vel far_took half) (tb-lands tb_pull (const (n2d 25))))
(assert-true "faster if far" (< far_took (* lob_took (const (n2d 0.75)))))
(defq tb_specks (list) tb_gone (arc-trail tb_specks tb_from vel tb_pull far_took +double_1/10 +double_0 +double_9 +double_2 +double_1 8 +double_1))
(assert-true "a trail's discs, no more than asked" (<= 1 (length tb_specks) 8))
(assert-true "each born as it was there" (< (elem-get (first tb_specks) 11) (elem-get (last tb_specks) 11)))
(assert-true "how far it has gone since the last, no more than apart" (<= +double_0 tb_gone +double_1))
(defq tb_held (list))
(assert-true "none if no time has gone, a game held, so none piled on one place"
	(and (= (arc-trail tb_held tb_from vel tb_pull far_took +double_0 +double_1/2 +double_9 +double_2 +double_1 8 +double_1) +double_1/2)
		(empty? tb_held)))

;sent ahead of what moves, to meet it there; at what stands, right at it
(defun tb-meets (vel speed pull far)
	; (tb-meets vel speed pull far) -> how far off it was as the shot got there
	(defq to (lead-at tb_to vel tb_from speed far))
	(bind '(way took) (arc-to tb_from to speed pull far))
	(vec-dist (arc-at tb_from way pull took) (nums-add tb_to (nums-scale vel took))))
(defq tb_going (const (doubles +double_9 +double_0 +double_2)))
(assert-true "meets what goes by" (< (tb-meets tb_going (const (n2d 400)) :nil :nil) (const (n2d 0.01))))
(assert-true "a slow shot lobbed too" (< (tb-meets tb_going (const (n2d 110)) tb_pull (const (n2d 60))) +double_1/5))
(assert-true "right at what stands" (tb-near? (lead-at tb_to tb_0 tb_from +tb_speed) tb_to))

;a foe's, for show: across the view in front of an eye, or at it
(defq tb_look (const (doubles +double_0 +double_0 +double_1)) tb_least +double_5 tb_more +double_4 tb_wander +double_1/2
	tb_past (map! (lambda () (bolt-past tb_look tb_least tb_more)) '() 0 400)
	tb_outs (sort (map (const third) tb_past) (# (if (< %0 %1) -1 1))))
(assert-true "all on the line it looks, from the least to the most"
	(every (# (and (= (first %0) (second %0) +double_0) (<= tb_least (third %0) (+ tb_least tb_more)))) tb_past))
(assert-true "most of them near" (< (elem-get tb_outs 200) (+ tb_least (* tb_more +double_1/2))))
(assert-true "about the line by no more than the wander"
	(every (# (<= (sqrt (+ (* (first %0) (first %0)) (* (second %0) (second %0)))) tb_wander))
		(map! (lambda () (bolt-past tb_look tb_least tb_more tb_wander)) '() 0 400)))
(assert-true "all at it, within the spread"
	(every (# (<= (vec-length %0) tb_wander)) (map! (lambda () (bolt-mark tb_look +double_1 tb_wander tb_least tb_more)) '() 0 400)))
(assert-true "none at it" (every (# (>= (third %0) tb_least)) (map! (lambda () (bolt-mark tb_look +double_0 tb_wander tb_least tb_more)) '() 0 400)))

;the lights, the nearest, none as many as short
(defq tb_lights (map (lambda (d) (light-of tb_0 (doubles (n2d d) +double_0 +double_0) +double_2 tb_way)) '(9 2 7 1 5))
	tb_vals (lights-vals (cat (lights-near tb_lights 4) (lights-near (list) 4))))
(assert-eq "the inputs of eight lights" 17 (length tb_vals))
(assert-list-eq "the nearest four, the nearest first" '(1 2 5 7) (map! (# (n2i (first (second %0)))) (list tb_vals) 0 4))
(assert-true "none has no brightness" (some! (# (= (elem-get (second %0) 3) +double_0)) (list tb_vals) :t 4 8))
(assert-true "lit if any is" (= (second (last tb_vals)) +double_1))
(assert-true "and not if none is" (= (second (last (lights-vals (lights-near (list) 8)))) +double_0))

;beacons by an app's own names, none for a name that has no beacon
(defq tb_rays (beacons-as (list (push (light-of (doubles +double_0 +double_0 +double_0) (doubles +double_1 +double_2 +double_3) +double_4 (doubles +double_0 +double_0 +double_5)) (doubles +double_1 +double_0 +double_0)))
	'((ray0 way0 hue0) (ray1 way1 hue1))))
(assert-list-eq "a beacon as its app names it, and one there is not" '(ray0 (1 2 3 4) way0 (0 0 5) hue0 (1 0 0) ray1 (0 0 0 0) way1 (0 0 0) hue1 (0 0 0))
	(reduce (lambda (out (name val)) (push out name (map (const n2i) val))) tb_rays (list)))

;lamps, the four nearest a place, each with its reach, none as many as short
(defq tb_lamps (lamps-vals (map (# (list (doubles (n2d %0) +double_0 +double_0) +double_9 (doubles (n2d %0) +double_1 +double_1))) '(8 -1 3)) (doubles +double_0 +double_0 +double_0)))
(assert-list-eq "a mesh's lamps, the nearest first" '((-1 9) (3 9) (8 9) (0 0)) (map! (lambda ((& (x & & reach))) (list (n2i x) (n2i reach))) (list tb_lamps) 0 4))
(assert-list-eq "and the colour of each" '(tone0 -1 tone1 3 tone2 8 tone3 0) (reduce! (lambda (out (name (r &ignore))) (push out name (n2i r))) (list tb_lamps) (list) 4 8))

;shots in flight, and the glow about each, going away or coming
(defq tb_shots (list (list 3 (doubles +double_0 +double_0 +double_-10) (doubles +double_0 +double_0 +double_-1) +double_1 +double_2 tb_way)
		(list 4 (doubles +double_0 +double_0 +double_-10) (doubles +double_0 +double_0 +double_1) +double_1 +double_2 tb_way +double_1 +double_-1))
	tb_drawn (bolts-draws tb_shots :nil tb_0 +bolt_files) tb_glows (bolts-glows tb_shots 9 :nil tb_0 +glow_files))
(assert-list-eq "each shot as its own mesh" '(3 4) (map (const first) tb_drawn))
(assert-eq "as it is drawn alone" (str (bolt-draw 4 :nil tb_0 (doubles +double_0 +double_0 +double_-10) (doubles +double_0 +double_0 +double_1) +double_1 +double_2 tb_way +bolt_files +double_1 +double_-1)) (str (second tb_drawn)))
(assert-list-eq "one glow goes away and one comes" (map (# (str (bolt-glow 9 :nil tb_0 (doubles +double_0 +double_0 +double_-10) (doubles +double_0 +double_0 %0) +double_1 +double_2 tb_way +glow_files))) (list +double_-1 +double_1))
	(map (# (str (first %0))) tb_glows))
