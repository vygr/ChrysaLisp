(report-header "GPU: bolts and missiles of any sides, spun either way, how they fly, and their light")

(import "lib/gpu/bolts.inc")
(import "lib/gpu/lights.inc")

(defq +tb_little 0.0001d +tb_speed 50d tb_0 (doubles 0d 0d 0d) tb_way (vec-norm (doubles 1d 2d -3d)))

(defun tb-tris (verts)
	;each triangle's three corners and the normal it gives
	(map (lambda (tri) (list (slice tri 0 3) (slice tri 7 10) (slice tri 14 17) (slice tri 4 7)))
		(partition (nums-convert verts (doubles)) 21)))

(defun tb-wrong (tris)
	;how many are wound clockwise, or have a normal not out of the solid
	(length (filter (lambda ((a b c n))
			(defq mid (nums-add a (nums-add b c)))
			(elem-set mid 2 (+ (third mid) 1.5d))
			(or (<= (nums-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) n) 0d) (< (nums-dot n mid) 0d)))
		tris)))

(defun tb-near? (a b)
	(< (vec-dist a b) +tb_little))

(assert-list-eq "a bolt is a box, a bolt of three sides, a missile has six sides, a missile of four sides" '(12 8 36 24) (list
	(length (tb-tris (bolt-verts)))
	(length (tb-tris (bolt-verts 3)))
	(length (tb-tris (missile-verts)))
	(length (tb-tris (missile-verts 4)))))
(assert-list-eq "every face wound and out: how many are not, of a bolt, of three sides and of six, a missile, of three sides and of eight" '(0 0 0 0 0 0)
	(map (# (tb-wrong (tb-tris %0))) (list (bolt-verts) (bolt-verts 3) (bolt-verts 6) (missile-verts) (missile-verts 3) (missile-verts 8))))

(defun tb-axes (angle)
	;a bolt's axes, the columns of its matrix, 2 wide and 4 long so its
	;side is 1
	(defq m (second (first (second (bolt-draw 1 :nil tb_0 (doubles 3d 1d 2d) tb_way 2d 4d
			tb_way +bolt_files angle)))))
	(map (lambda (i) (doubles (elem-get m i) (elem-get m (+ i 4)) (elem-get m (+ i 8)))) '(0 1 2 3)))

(assert-list-eq "along its way as long as asked, its head where it is, right handed so not inside out, not turned and turned" '((:t :t :t) (:t :t :t))
	(map (lambda (angle)
		(bind '(x y z at) (tb-axes angle))
		(list (tb-near? z (nums-scale tb_way 4d)) (tb-near? at (doubles 3d 1d 2d)) (tb-near? (vec-cross-3d x y) tb_way)))
		(list :nil 1d)))

;spun by a little either way, its side goes toward its up or from it, up
;a quarter turn clockwise of it seen from behind
(bind '(side up &ignore) (tb-axes 0d))
(assert-true "clockwise for more than 0" (> (nums-dot (first (tb-axes 0.1d)) up) 0d))

(defun tb-tip (&optional tip)
	(second (third (third (bolt-draw 1 :nil tb_0 tb_way tb_way 1d 1d tb_way +bolt_files 0d tip)))))

(assert-true "hot at its head" (= (tb-tip) 1d))
(assert-true "a missile at its tail" (= (tb-tip -1d) -1d))

;a flight straight or lobbed, landing where it is sent as long as it takes
(defq tb_from (doubles 1d 2d 3d) tb_to (const (doubles 60d 5d -80d)) tb_pull (const (doubles 0d -30d 0d)))
(defun tb-lands (pull far)
	(bind '(vel took) (arc-to tb_from tb_to +tb_speed pull far))
	(assert-true "and lands where it is sent" (tb-near? (arc-at tb_from vel pull took) tb_to))
	(list vel took (arc-at tb_from vel pull (* took 0.5d))))
(defq tb_mid (nums-scale (nums-add tb_from tb_to) 0.5d))
(bind '(vel took half) (tb-lands :nil :nil))
(assert-list-eq "straight at its speed, straight through the middle" '(:t :t) (list
	(< (abs (- (vec-length vel) +tb_speed)) +tb_little)
	(if (tb-near? half tb_mid) :t)))
(bind '(vel lob_took half) (tb-lands tb_pull :nil))
(assert-list-eq "lobbed takes as long, lobbed is over the middle" '(:t :t) (list
	(< (abs (- took lob_took)) +tb_little)
	(> (- (second half) (second tb_mid)) 5d)))
(assert-true "slowing up and down as it goes" (tb-near? (arc-vel vel tb_pull 1d) (nums-add vel tb_pull)))
(bind '(vel far_took half) (tb-lands tb_pull 25d))
(assert-true "faster if far" (< far_took (* lob_took 0.75d)))
(defq tb_specks (list) tb_gone (arc-trail tb_specks tb_from vel tb_pull far_took 0.1d 0d 9d 2d 1d 8 1d))
(assert-list-eq "a trail's discs, no more than asked, each born as it was there, how far it has gone since the last, no more than apart" '(:t :t :t) (list
	(<= 1 (length tb_specks) 8)
	(< (elem-get (first tb_specks) 11) (elem-get (last tb_specks) 11))
	(<= 0d tb_gone 1d)))
(defq tb_held (list))
(assert-true "none if no time has gone, a game held, so none piled on one place"
	(and (= (arc-trail tb_held tb_from vel tb_pull far_took 0d 0.5d 9d 2d 1d 8 1d) 0.5d)
		(empty? tb_held)))

;sent ahead of what moves, to meet it there; at what stands, right at it
(defun tb-meets (vel speed pull far)
	; (tb-meets vel speed pull far) -> how far off it was as the shot got there
	(defq to (lead-at tb_to vel tb_from speed far))
	(bind '(way took) (arc-to tb_from to speed pull far))
	(vec-dist (arc-at tb_from way pull took) (nums-add tb_to (nums-scale vel took))))
(defq tb_going (const (doubles 9d 0d 2d)))
(assert-true "meets what goes by" (< (tb-meets tb_going 400d :nil :nil) 0.01d))
(assert-true "a slow shot lobbed too" (< (tb-meets tb_going 110d tb_pull 60d) 0.2d))
(assert-true "right at what stands" (tb-near? (lead-at tb_to tb_0 tb_from +tb_speed) tb_to))

;a foe's, for show: across the view in front of an eye, or at it
(defq tb_look (const (doubles 0d 0d 1d)) tb_least 5d tb_more 4d tb_wander 0.5d
	tb_past (map! (lambda () (bolt-past tb_look tb_least tb_more)) '() 0 400)
	tb_outs (sort (map (const third) tb_past) (# (if (< %0 %1) -1 1))))
(assert-true "all on the line it looks, from the least to the most"
	(every (# (and (= (first %0) (second %0) 0d) (<= tb_least (third %0) (+ tb_least tb_more)))) tb_past))
(assert-true "most of them near" (< (elem-get tb_outs 200) (+ tb_least (* tb_more 0.5d))))
(assert-true "about the line by no more than the wander"
	(every (# (<= (sqrt (+ (* (first %0) (first %0)) (* (second %0) (second %0)))) tb_wander))
		(map! (lambda () (bolt-past tb_look tb_least tb_more tb_wander)) '() 0 400)))
(assert-list-eq "all at it, within the spread, none at it" '(:t :t) (list
	(if (every (# (<= (vec-length %0) tb_wander)) (map! (lambda () (bolt-mark tb_look 1d tb_wander tb_least tb_more)) '() 0 400)) :t)
	(if (every (# (>= (third %0) tb_least)) (map! (lambda () (bolt-mark tb_look 0d tb_wander tb_least tb_more)) '() 0 400)) :t)))

;beacons by an app's own names, none for a name that has no beacon
(defq tb_rays (beacons-as (list (push (light-of (doubles 0d 0d 0d) (doubles 1d 2d 3d) 4d (doubles 0d 0d 5d)) (doubles 1d 0d 0d)))
	'((ray0 way0 hue0) (ray1 way1 hue1))))
(assert-list-eq "a beacon as its app names it, and one there is not" '(ray0 (1 2 3 4) way0 (0 0 5) hue0 (1 0 0) ray1 (0 0 0 0) way1 (0 0 0) hue1 (0 0 0))
	(reduce (lambda (out (name val)) (push out name (map (const n2i) val))) tb_rays (list)))

;shots in flight, and the glow about each, going away or coming
(defq tb_shots (list (list 3 (doubles 0d 0d -10d) (doubles 0d 0d -1d) 1d 2d tb_way)
		(list 4 (doubles 0d 0d -10d) (doubles 0d 0d 1d) 1d 2d tb_way 1d -1d))
	tb_drawn (bolts-draws tb_shots :nil tb_0 +bolt_files) tb_glows (bolts-glows tb_shots 9 :nil tb_0 +glow_files))
(assert-list-eq "each shot as its own mesh, as it is drawn alone" (list '(3 4) (str (bolt-draw 4 :nil tb_0 (doubles 0d 0d -10d) (doubles 0d 0d 1d) 1d 2d tb_way +bolt_files 1d -1d))) (list
	(map (const first) tb_drawn)
	(str (second tb_drawn))))
(assert-list-eq "one glow goes away and one comes" (map (# (str (bolt-glow 9 :nil tb_0 (doubles 0d 0d -10d) (doubles 0d 0d %0) 1d 2d tb_way +glow_files))) (list -1d 1d))
	(map (# (str (first %0))) tb_glows))
