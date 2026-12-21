(report-header "What can be wrecked: a tower of an app's own, of plain boxes on flat ground")

;nothing here is Armour's: a tower of one mass, 3 bays by 2 and 6 storeys,
;each bay of wall two leaves, side by side, each bay square of floor one,
;its tree made by hand, (wreck-tree), and a class over Wreck that says only
;how the mass is cut
(import "lib/wreck/tree.inc")
(import "lib/wreck/wreck.inc")

(defq +wt_bay +double_4 +wt_high +double_3 +wt_thick (n2d 0.3) +wt_dt (/ +double_1 (n2d 60))
	wt_ni 3 wt_nj 2 wt_floors 6 wt_perim 10 wt_n 6 wt_id +double_7
	wt_x (* (n2d wt_ni) +wt_bay) wt_z (* (n2d wt_nj) +wt_bay) wt_y (* (n2d wt_floors) +wt_high)
	wt_mass (list +double_0 +double_0 wt_x wt_z +double_0 wt_y +double_1 wt_id)
	;how far off the ground goes and where it is cut, where a shot comes from, how far it goes
	;and how high it is to miss
	+wt_out (n2d 60) +wt_split (n2d 45) +wt_off (n2d 30) +wt_far (n2d 100) +wt_over (n2d 40))

(defun wt-leaf (name lo hi)
	; (wt-leaf name lo hi) -> node
	(list name '() 0 lo hi '() '() (list "box" (wreck-inst lo (quat-unity) (nums-sub hi lo) +double_1 wt_id lo
		+double_0 +double_0 +double_0 +double_0))))

(defun wt-section (name lo hi leaves)
	; (wt-section name lo hi leaves) -> node
	;none of its leaves hides a face of another
	(list name '() 0 lo hi leaves '() (map (lambda (&) (nums -1 -1 -1 -1 -1 -1)) leaves)))

(defun wt-walls (j)
	; (wt-walls j) -> (node ...)
	;storey j's bays of wall, round it as (:live) has them: along the far
	;z from x 0, down the far x, back along z 0 and up x 0
	(defq y0 (* (n2d j) +wt_high) y1 (+ y0 +wt_high))
	(map! (lambda ()
			(defq c (!))
			(bind '(x0 z0 x1 z1) (cond
				((< c 3) (list (n2d c) wt_z (n2d (inc c)) :nil))
				((< c 5) (list wt_x (n2d (- 4 c)) :nil (n2d (- 5 c))))
				((< c 8) (list (n2d (- 7 c)) +wt_thick (n2d (- 8 c)) :nil))
				(:t (list +wt_thick (n2d (- c 8)) :nil (n2d (- c 7))))))
			(cond
				;along x, its leaves one after the other along it
				((not z1)
					(defq a (* x0 +wt_bay) b (* x1 +wt_bay) m (* (+ a b) +double_1/2) zb (- z0 +wt_thick))
					(wt-section :wall (doubles a y0 zb) (doubles b y1 z0)
						(list (wt-leaf :brick (doubles a y0 zb) (doubles m y1 z0)) (wt-leaf :brick (doubles m y0 zb) (doubles b y1 z0)))))
				(:t (defq a (* z0 +wt_bay) b (* z1 +wt_bay) m (* (+ a b) +double_1/2) xb (- x0 +wt_thick))
					(wt-section :wall (doubles xb y0 a) (doubles x0 y1 b)
						(list (wt-leaf :brick (doubles xb y0 a) (doubles x0 y1 m)) (wt-leaf :brick (doubles xb y0 m) (doubles x0 y1 b)))))))
		'() 0 wt_perim))

(defun wt-bays (j)
	; (wt-bays j) -> (node ...)
	;storey j's floor over it, a bay square each
	(defq y1 (* (n2d (inc j)) +wt_high) y0 (- y1 +wt_thick))
	(map! (lambda ()
			(defq a (* (n2d (% (!) wt_ni)) +wt_bay) b (* (n2d (/ (!) wt_ni)) +wt_bay)
				lo (doubles a y0 b) hi (doubles (+ a +wt_bay) y1 (+ b +wt_bay)))
			(wt-section :floor lo hi (list (wt-leaf :slab lo hi))))
		'() 0 wt_n))

(defun wt-tree ()
	; (wt-tree) -> (keys names sheets masses snames)
	(bind '(keys names masses snames) (wreck-tree
		(list (list :mass '() 0 :nil :nil (map! (# (list :storey '() 0 :nil :nil (cat (wt-walls (!)) (wt-bays (!))))) '() 0 wt_floors)))
		(list (list wt_floors wt_perim
			(map! (lambda ()
					(defq c (% (!) wt_n) j (/ (!) wt_n) a (* (n2d (% c wt_ni)) +wt_bay) b (* (n2d (/ c wt_ni)) +wt_bay))
					(list (doubles (+ a +double_2) (- (* (n2d (inc j)) +wt_high) (* +wt_thick +double_1/2)) (+ b +double_2))
						(doubles +wt_bay +wt_thick +wt_bay) (doubles a b)))
				'() 0 (* wt_floors wt_n))
			wt_ni wt_nj))))
	;not seen far off as anything of its own
	(each (# (push %0 (floats))) masses)
	(list keys names '() masses snames))

(defclass Wt-wreck (&optional render) (Wreck render '("box") 10000000)
	(def this :kind_plain +double_1 :landed (list))
	;its leaves, 3 m long, a missile flies past, its sections, 4, it meets
	(defmethod :aim_small () (const (n2d 3.5)))
	;flat ground under it and round it, each piece the once
	(defmethod :land (x0 z0 x1 z1 &optional most)
		;in two halves, the one it stands on and what is past it, a piece
		;at a time if asked
		(setq most (ifn most 2))
		(each (lambda (a b)
				(when (and (> most 0) (< a x1) (> b x0) (not (find a (get :landed this))))
					(push (get :landed this) a) (-- most)
					(wreck-tile this a (neg +wt_out) b +wt_out +double_0)))
			(list (neg +wt_out) +wt_split) (list +wt_split +wt_out))
		(= most 0)))

(defq wt_now +double_0)
(defun wt-run (wreck n)
	; (wt-run wreck n)
	(times n
		(. wreck :step +wt_dt (setq wt_now (+ wt_now +wt_dt)))
		(. wreck :batches)))

(defun wt-standing (wreck)
	; (wt-standing wreck) -> num
	;how many of its things stand in their cells still
	(length (filter (# (and %0 (elem-get %0 +rec_mass) (find (elem-get %0 +rec_state) '(:still :shake :falling)))) (get :recs wreck))))

(defun wt-there (wreck)
	; (wt-there wreck) -> (thing ...)
	;the things of it not gone
	(defq out (list))
	(each (# (and %0 (nql (elem-get %0 +rec_state) :gone) (push out (!)))) (get :recs wreck))
	out)

;the tree made flat
(defq wt_tree (wt-tree))
(bind '(keys names & masses snames) wt_tree)
(assert-list-eq "a tree made flat has each shape once" '("box") keys)
(assert-list-eq "and each name of a leaf once" '(:brick :slab) names)
(assert-list-eq "and of a section" '(:wall :floor) snames)
(bind '(bufs hidden secs & lohi boxes lkeys lplaces (floors perim ni nj square slabs) runs shown rows rboxes far) (first masses))
(assert-eq "its sections are all there" (* wt_floors (+ wt_perim wt_n) +parts_sec) (length secs))
(assert-eq "its leaves have an instance each" (* wt_floors (+ (* wt_perim 2) wt_n) +leaf_inst) (length (first bufs)))
(assert-eq "and a box each" (* wt_floors (+ (* wt_perim 2) wt_n) 6) (length boxes))
(assert-list-eq "how it is cut goes with it" (list wt_floors wt_perim wt_ni wt_nj) (list floors perim ni nj))
(assert-list-eq "where its first bay square starts and how big it is" (doubles +double_0 +double_0 +wt_bay +wt_bay) square)
(assert-eq "a box a slab" (* wt_floors wt_n 6) (length slabs))
(assert-eq "each storey's sections, all that have leaves" (* wt_floors (+ wt_perim wt_n)) (reduce (# (+ %0 (length %1))) rows 0))
(assert-list-eq "a storey's its walls then its floor" (cat (slice (map! (const !) '() 0 wt_perim) 0 -1) (map! (const !) '() (* wt_floors wt_perim) (+ (* wt_floors wt_perim) wt_n)))
	(map (# (+ %0 0)) (first rows)))
(assert-true "and the box round them is what holds each" (every (lambda (ps (lo hi))
		(every (# (and (every (const <=) lo (slice lohi (* %0 6) (+ (* %0 6) 3))) (every (const >=) hi (slice lohi (+ (* %0 6) 3) (+ (* %0 6) 6))))) ps))
	rows rboxes))
(assert-eq "all of them there" (* wt_floors (+ wt_perim wt_n)) (reduce + shown 0))
(assert-eq "no slab's piece in a run of its shape" (* wt_floors wt_perim 3) (length (first runs)))

;a tower left alone stands, one thing
(defq wt_one (Wt-wreck))
(. wt_one :make-tree (list wt_mass) wt_tree)
(assert-true "a tower made live is" (. wt_one :live? wt_id))
(assert-true "and no other" (not (. wt_one :live? +double_8)))
(assert-eq "it is one thing till it is shot" 1 (wt-standing wt_one))
(assert-eq "only the ground near it made as it is opened" 1 (length (get :landed wt_one)))
(wt-run wt_one 60)
(assert-eq "left alone it stands" 1 (wt-standing wt_one))
(assert-true "the rest of the ground made since, and no more to come" (and (= (length (get :landed wt_one)) 2) (empty? (get :lands wt_one))))
(defq wt_hit (. wt_one :aim (doubles +double_6 +double_4 (neg +wt_off)) (doubles +double_0 +double_0 +double_1) +wt_far))
(assert-true "a shot at it hits its wall" (and wt_hit (< (abs (- (first wt_hit) +wt_off)) +double_1/2)))
(assert-true "a shot over it does not"
	(not (. wt_one :aim (doubles +double_6 +wt_over (neg +wt_off)) (doubles +double_0 +double_0 +double_1) +wt_far)))

;a tree in front of it, its trunk a box from a corner at its foot and its
;crown another over it: a shot meets it, but one asked to go through trees
;meets the wall behind
(defq wt_trunk (floats (const (n2f 5.5)) +float_0 (const (n2f -15)) +float_0 +float_0 +float_0 +float_0 +float_1 +float_1 +float_6 +float_1 +float_0)
	wt_crown (floats +float_4 +float_5 (const (n2f -16.5)) +float_0 +float_0 +float_0 +float_0 +float_1 +float_4 +float_3 +float_4 +float_0)
	wt_treed (Wt-wreck))
(. wt_treed :make-tree (list wt_mass) wt_tree)
(. wt_treed :plant 0 (list (list "trunk" 0 wt_trunk) (list "crown" 0 wt_crown)))
(defq wt_from (doubles +double_6 +double_4 (neg +wt_off)) wt_on (doubles +double_0 +double_0 +double_1)
	wt_tree_hit (. wt_treed :aim wt_from wt_on +wt_far) wt_through (. wt_treed :aim wt_from wt_on +wt_far :nil :t))
(assert-true "a shot meets a tree in its way" (and wt_tree_hit (< (first wt_tree_hit) (- +wt_off +double_10)) (not (second wt_tree_hit))))
(assert-true "and through the trees, the wall behind" (and wt_through (< (abs (- (first wt_through) +wt_off)) +double_1/2)))
(assert-true "as a missile's too" (and (defq wt_m (. wt_treed :aim wt_from wt_on +wt_far :t :t)) (< (abs (- (first wt_m) +wt_off)) +double_1/2)))

;one made ready for a shot on its way is opened, a bit at a time, and
;nothing of it seen: it all stands, none of it moves, none is dust
;a tree torn apart by a blast, then its pieces blasted again as they fly:
;each given only its throw, (wreck-blown), as heavy as it is, (tree-kick),
;where it was thrown as a brick and given what it had once more, 4.8 and
;6.5 m/s faster
(defq wt_torn (Wt-wreck))
(. wt_torn :make-tree (list wt_mass) wt_tree)
(. wt_torn :plant 0 (list (list "trunk" 0 wt_trunk) (list "crown" 0 wt_crown)))
(. wt_torn :blast (doubles +double_6 +double_1/2 (const (n2d -14.5))))
(defq wt_mover (. (get :world wt_torn) :mover)
	wt_pieces (filter (# (bind '(& of &ignore) (elem-get (get :recs wt_torn) %0)) (and (list? of) (eql (first of) :felled)))
		(get :moving wt_torn))
	wt_was (map (# (cat (. wt_mover :velocity %0))) wt_pieces))
(assert-true "a tree torn apart by a blast, its pieces flying" (nempty? wt_pieces))
(. wt_torn :blast (doubles +double_6 +double_5 (const (n2d -10.5))))
(assert-true "blasted again, thrown as heavy as they are, not as bricks"
	(every (# (< (vec-length (nums-sub (. wt_mover :velocity %0) %1)) +double_5)) wt_pieces wt_was))

(defq wt_two (Wt-wreck) wt_to (doubles +double_0 (- wt_y +double_1) +double_0) wt_goes 1)
(. wt_two :make-tree (list wt_mass) wt_tree)
(assert-true "no time for it, there is more to do" (. wt_two :ready wt_to :nil 0))
(assert-eq "but one thing is done, the mass its storeys" wt_floors (wt-standing wt_two))
(while (and (< wt_goes 1000) (. wt_two :ready wt_to :nil 0)) (++ wt_goes))
(assert-true "so however slow the machine it is done" (< 1 wt_goes 1000))
(assert-true "made ready it is many things" (> (wt-standing wt_two) wt_floors))
(wt-run wt_two 60)
(assert-true "all of them still, none moving and none dust"
	(and (= (wt-standing wt_two) (length (wt-there wt_two))) (empty? (get :moving wt_two)) (empty? (. wt_two :dusted))))
(assert-true "a section each near it, in its cell" (every (# (>= %0 0)) (third (first (get :masses wt_two)))))
(defq wt_many (wt-standing wt_two))
(assert-true "made ready again there is none to do" (and (not (. wt_two :ready wt_to :nil 100000)) (= wt_many (wt-standing wt_two))))
(assert-true "and the blast breaks it" (> (. wt_two :blast wt_to) 0))

;a blast at one corner of its top opens it and leaves the rest standing
(assert-true "a blast breaks some of it" (> (. wt_one :blast (doubles +double_0 (- wt_y +double_1) +double_0)) 0))
(wt-run wt_one 300)
(assert-true "the rest of it stands" (> (wt-standing wt_one) 1))
(assert-true "what stood under it still does" (. wt_one :crash (doubles wt_x +double_1 wt_z) +double_1))

;its ground storey shot away all round, what stood on it comes down
(each (lambda ((x z)) (. wt_one :blast (doubles (n2d x) +double_1 (n2d z))) (wt-run wt_one 10))
	'((0 0) (6 0) (12 0) (12 4) (12 8) (6 8) (0 8) (0 4) (4 4) (8 4) (0 0) (6 0) (12 0) (12 8) (6 8) (0 8)))
(wt-run wt_one 1200)
(assert-eq "with its ground storey gone none of it stands" 0 (wt-standing wt_one))
(defq wt_mover (. (get :world wt_one) :mover) wt_at (map (# (cat (. wt_mover :place %0))) (wt-there wt_one)))
(assert-true "there is rubble" (nempty? wt_at))
(assert-true "none of it hangs in the air" (every (# (< (second %0) +wt_high)) wt_at))
(assert-true "nor is under the ground" (every (# (> (second %0) +double_-1)) wt_at))
(assert-eq "and none of it moves" 0 (length (get :moving wt_one)))

;with as many things moving as may, a missile still throws some of what it
;breaks: room is made for it among them, where all of it went to dust. As
;many towers in the one place as it takes, shot at their tops, then low
(defq wt_full (Wt-wreck) wt_top (- wt_y +double_1) wt_moving (# (map (# (elem-get (get :recs wt_full) %0)) (get :moving wt_full))))
(each! (lambda () (. wt_full :make-tree (list (push (slice wt_mass 0 -2) (n2d (+ (!) 10)))) wt_tree)) '() 0 48)
(each (lambda ((x z)) (. wt_full :blast (doubles (n2d x) wt_top (n2d z)) +double_6)) '((0 0) (12 0) (12 8) (0 8)))
(wt-run wt_full 3)
(defq wt_before (wt_moving))
(assert-eq "as many moving as may" +moving_most (length wt_before))
(. wt_full :blast (doubles +double_6 +double_1 +double_0) +double_10)
(defq wt_after (wt_moving) wt_thrown (filter (# (not (find %0 wt_before))) wt_after))
(assert-true (cat "a missile throws some still, " (str (length wt_thrown))) (>= (length wt_thrown) 100))
(assert-true "and no more move than may" (<= (length wt_after) +moving_most))

;a big blast that goes out over a few steps, (:wave), breaks as many as one
;all at once, the near first, and is told of the once as it is done; what
;stood on what it broke is not asked till then
(defq wt_low (doubles +double_0 +double_1 +double_0) wt_broke (map (lambda (wave)
		(defq wreck (Wt-wreck) gone (list))
		(. wreck :make-tree (list wt_mass) wt_tree)
		(while (. wreck :ready wt_low +double_10 100000))
		(wt-run wreck 1)
		(cond
			(wave (. wreck :wave wt_low +double_10)
				(push gone (+ (length (get :dusted wreck)) (length (get :moving wreck))))
				(assert-true "a wave is not told of before it is done" (empty? (. wreck :waved)))
				;the step of the frame it began in does no more of it
				(wt-run wreck 2)
				(push gone (+ (length (get :dusted wreck)) (length (get :moving wreck))))
				(wt-run wreck 2)
				(push gone (+ (length (get :dusted wreck)) (length (get :moving wreck))))
				(assert-true "it goes out over a few steps" (< 0 (first gone) (second gone) (third gone)))
				(defq told (. wreck :waved))
				(assert-eq "it is told of once done" 1 (length told))
				(assert-true "and the once" (empty? (. wreck :waved)))
				(assert-list-eq "where it was and how far" (cat wt_low (doubles +double_10)) (cat (first (first told)) (doubles (second (first told)))))
				(third (first told)))
			(:t (. wreck :blast wt_low +double_10))))
	'(:nil :t)))
(assert-true "a wave breaks some" (> (second wt_broke) 0))
(assert-eq "as many as one all at once" (first wt_broke) (second wt_broke))

;a wreck done with has the render let go of every mesh it made, one blown
;up and fallen, its rubble and all; and before that lets go of each it has
;made again
(defclass Wt-render () :nil
	(def this :had (Fset 101) :made 0)
	(defmethod :mesh (id &ignore) (def this :made (inc (get :made this))) (. (get :had this) :insert id) this)
	(defmethod :unmesh (id) (. (get :had this) :erase id) this))
(defun wt-had (render)
	(defq n 0)
	(. (get :had render) :each (lambda (&) (setq n (inc n))))
	n)
(defq wt_render (Wt-render) wt_wreck (Wt-wreck wt_render))
(. wt_wreck :make-tree (list wt_mass) wt_tree)
(wt-run wt_wreck 1)
(. wt_wreck :blast wt_low +double_10)
(wt-run wt_wreck 240)
;a missile's aim, past the small: of the pieces at rest, each looked at
;from above, one shorter than (:aim_small) looked past, one longer
;met, this tower's leaves small and its sections not
(defq wt_small 0 wt_big 0 wt_down (doubles +double_0 +double_-1 +double_0) wt_world (get :world wt_wreck))
(each (lambda (rec)
		(when (and rec (not (elem-get rec +rec_mass)) (eql (elem-get rec +rec_state) :still))
			(defq at (nums-add (. (. wt_world :mover) :place (!)) (doubles +double_0 +double_10 +double_0))
				top (. wt_world :cast at wt_down +double_10 +double_0 (const (bit-mask +type_part +type_ground +type_whole))))
			(when (and top (= (first top) (!)))
				(defq past (. wt_wreck :aim at wt_down +double_10 :t))
				(if (< (reduce max (elem-get rec +rec_dims)) (. wt_wreck :aim_small))
					(if (or (not past) (> (first past) (second top))) (++ wt_small) (setq wt_small -1000))
					(if (and past (= (first past) (second top))) (++ wt_big) (setq wt_big -1000))))))
	(get :recs wt_wreck))
(assert-true "a missile flies past a small piece" (> wt_small 0))
(assert-true "and meets one as big as a section" (> wt_big 0))

(assert-true "a wreck keeps what it draws, not all it made" (< 1 (wt-had wt_render) (get :made wt_render)))
(. wt_wreck :unmesh)
(assert-eq "and once done with, none" 0 (wt-had wt_render))
