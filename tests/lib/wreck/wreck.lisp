;assures lib/wreck/tree
(report-header "What can be wrecked: a tower of an app's own, of plain boxes on flat ground")

;nothing here is Armour's: a tower of one mass, 3 bays by 2 and 6 storeys,
;each bay of wall two leaves, side by side, each bay square of floor one,
;its tree made by hand, (wreck-tree), and a class over Wreck that says only
;how the mass is cut
(import "lib/wreck/tree.inc")
(import "lib/wreck/wreck.inc")

(defq +wt_same (n2d 0.0001) +wt_bay +double_4 +wt_high +double_3 +wt_thick (n2d 0.3) +wt_dt (/ +double_1 (n2d 60))
	wt_ni 3 wt_nj 2 wt_floors 6 wt_perim 10 wt_n 6 wt_id +double_7
	wt_x (* (n2d wt_ni) +wt_bay) wt_z (* (n2d wt_nj) +wt_bay) wt_y (* (n2d wt_floors) +wt_high)
	wt_mass (list +double_0 +double_0 wt_x wt_z +double_0 wt_y +double_1 wt_id)
	;how far off the ground goes and where it is cut, where a shot comes from, how far it goes
	;and how high it is to miss
	+wt_out (n2d 60) +wt_split (n2d 45) +wt_off (n2d 30) +wt_far (n2d 100) +wt_over (n2d 40))

;the key of the shape of a leaf of its walls, that of a floor's the box
(defq wt_brick "box")
(defun wt-leaf (name lo hi)
	; (wt-leaf name lo hi) -> node
	(list name '() 0 lo hi '() '() (list (if (eql name :brick) wt_brick "box") (wreck-inst lo (quat-unity) (nums-sub hi lo) +double_1 wt_id lo
		+double_0 +double_0 +double_0 +double_0))))

(defun wt-section (name lo hi leaves)
	; (wt-section name lo hi leaves) -> node
	;none of its leaves hides a face of another
	(list name '() 0 lo hi leaves '() (map (lambda (&) (nums -1 -1 -1 -1 -1 -1)) leaves)))

(defun wt-walls (j base)
	; (wt-walls j base) -> (node ...)
	;storey j's bays of wall over base, round it as (:live) has them: along
	;the far z from x 0, down the far x, back along z 0 and up x 0
	(defq y0 (+ base (* (n2d j) +wt_high)) y1 (+ y0 +wt_high))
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

(defun wt-bays (j base)
	; (wt-bays j base) -> (node ...)
	;storey j's floor over it, over base, a bay square each
	(defq y1 (+ base (* (n2d (inc j)) +wt_high)) y0 (- y1 +wt_thick))
	(map! (lambda ()
			(defq a (* (n2d (% (!) wt_ni)) +wt_bay) b (* (n2d (/ (!) wt_ni)) +wt_bay)
				lo (doubles a y0 b) hi (doubles (+ a +wt_bay) y1 (+ b +wt_bay)))
			(wt-section :floor lo hi (list (wt-leaf wt_floor_leaf lo hi))))
		'() 0 wt_n))

(defun wt-tree (&optional bases)
	; (wt-tree [bases]) -> (keys names sheets masses snames)
	;a tower's mass over each base, the ground if none
	(setd bases (list +double_0))
	(bind '(keys names masses snames) (wreck-tree
		(map (lambda (base)
				(list :mass '() 0 :nil :nil (map! (# (list :storey '() 0 :nil :nil (cat (wt-walls (!) base) (wt-bays (!) base)))) '() 0 wt_floors)))
			bases)
		(map (lambda (base)
				(list wt_floors wt_perim
					(map! (lambda ()
							(defq c (% (!) wt_n) j (/ (!) wt_n) a (* (n2d (% c wt_ni)) +wt_bay) b (* (n2d (/ c wt_ni)) +wt_bay))
							(list (doubles (+ a +double_2) (- (+ base (* (n2d (inc j)) +wt_high)) (* +wt_thick +double_1/2)) (+ b +double_2))
								(doubles +wt_bay +wt_thick +wt_bay) (doubles a b)))
						'() 0 (* wt_floors wt_n))
					wt_ni wt_nj))
			bases)))
	;not seen far off as anything of its own
	(each (# (push %0 (floats))) masses)
	(list keys names '() masses snames))

(defclass Wt-wreck (&optional render) (Wreck render 10000000)
	(def this :kind_plain +double_1)
	;its leaves, 3 m long, a missile flies past, its sections, 4, it meets
	(defmethod :aim_small () (const (n2d 3.5)))
	;flat ground under it and round it made as it is made live, (:made),
	;in two halves, the one it stands on and what is past it, its top at 0
	(defmethod :made (ms)
		(each (lambda (a b)
				(. (get :world this) :fix :ground :ground (doubles (* (+ a b) +double_1/2) +double_-5 +double_0)
					(list :box (* (- b a) +double_1/2) +double_5 +wt_out) :type +type_ground))
			(list (neg +wt_out) +wt_split) (list +wt_split +wt_out))
		this))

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
;what a floor's leaf is named, the library's :slab, its floors drawn as
;few boxes as cover them, (wreck-floor)
(defq wt_floor_leaf :slab)
(defq wt_tree (wt-tree))
(bind '(keys names & masses snames) wt_tree)
(assert-list-eq "a tree made flat has each shape once, and each name of a leaf once, and of a section" '(("box") (:brick :slab) (:wall :floor)) (list
	keys
	names
	snames))
(bind '(bufs hidden secs & lohi boxes lkeys lplaces (floors perim ni nj square slabs) runs shown rows rboxes far) (first masses))
(assert-list-eq "how it is cut goes with it, where its first bay square starts and how big it is" (list (list wt_floors wt_perim wt_ni wt_nj) (doubles +double_0 +double_0 +wt_bay +wt_bay)) (list
	(list floors perim ni nj)
	square))
(assert-list-eq "a storey's its walls then its floor" (cat (slice (map! (const !) '() 0 wt_perim) 0 -1) (map! (const !) '() (* wt_floors wt_perim) (+ (* wt_floors wt_perim) wt_n)))
	(map (# (+ %0 0)) (first rows)))
(assert-true "and the box round them is what holds each" (every (lambda (ps (lo hi))
		(every (# (and (every (const <=) lo (slice lohi (* %0 6) (+ (* %0 6) 3))) (every (const >=) hi (slice lohi (+ (* %0 6) 3) (+ (* %0 6) 6))))) ps))
	rows rboxes))
(assert-list-eq "its sections, an instance and a box a leaf, a box a slab, all shown, and no slab's piece in a run of its shape"
	(map (# (* wt_floors %0)) (list (* (+ wt_perim wt_n) +sec_size) (* (+ (* wt_perim 2) wt_n) +inst_size) (* (+ (* wt_perim 2) wt_n) 6)
		(* wt_n 6) (+ wt_perim wt_n) (* wt_perim 3)))
	(list (length secs) (length (first bufs)) (length boxes) (length slabs) (reduce + shown 0) (length (first runs))))

;a tower left alone stands, one thing
(defq wt_one (Wt-wreck))
(. wt_one :make-tree (list wt_mass) wt_tree)
(assert-list-eq "a tower made live is, and no other" '(:t :t) (list
	(if (. wt_one :live? wt_id) :t)
	(not (. wt_one :live? +double_8))))
(wt-run wt_one 60)
(assert-eq "left alone it stands" 1 (wt-standing wt_one))
(defq wt_hit (. wt_one :aim (doubles +double_6 +double_4 (neg +wt_off)) (doubles +double_0 +double_0 +double_1) +wt_far))
(assert-list-eq "a shot at it hits its wall, a shot over it does not" '(:t :t) (list
	(and wt_hit (< (abs (- (first wt_hit) +wt_off)) +double_1/2) :t)
	(not (. wt_one :aim (doubles +double_6 +wt_over (neg +wt_off)) (doubles +double_0 +double_0 +double_1) +wt_far))))

;a post in front of it, fixed, of a type of the app's own, which holds
;what lies on it, (:fixed_types): a shot meets it, but one asked to go
;through what is of that type meets the wall behind
(defq wt_posted (Wt-wreck) wt_from (doubles +double_6 +double_4 (neg +wt_off)) wt_on (doubles +double_0 +double_0 +double_1))
(. wt_posted :make-tree (list wt_mass) wt_tree)
(bits +type_wt +type_size
	(bit post))
(def wt_posted :fixed_types (const (bit-mask +type_ground +type_whole +type_wt_post)))
(. (get :world wt_posted) :fix :post :ground (const (doubles +double_6 +double_3 (n2d -15))) (list :box +double_1/2 +double_3 +double_1/2) :type +type_wt_post)
(defq wt_post_hit (. wt_posted :aim wt_from wt_on +wt_far) wt_through (. wt_posted :aim wt_from wt_on +wt_far :nil +type_wt_post))
(assert-list-eq "a shot meets a post of the app's own in its way, and through what is of its type, the wall behind, as a missile's too" '(:t :t :t) (list
	(and wt_post_hit (< (first wt_post_hit) (- +wt_off +double_10)) (not (second wt_post_hit)) :t)
	(and wt_through (< (abs (- (first wt_through) +wt_off)) +double_1/2) :t)
	(and (defq wt_m (. wt_posted :aim wt_from wt_on +wt_far :t +type_wt_post)) (< (abs (- (first wt_m) +wt_off)) +double_1/2) :t)))

;one made ready for a shot on its way is opened, a bit at a time, and
;nothing of it seen: it all stands, none of it moves, none is dust
(defq wt_two (Wt-wreck) wt_to (doubles +double_0 (- wt_y +double_1) +double_0) wt_goes 1)
(. wt_two :make-tree (list wt_mass) wt_tree)
(assert-list-eq "no time for it, there is more to do, but one thing is done, the mass its storeys" (list :t wt_floors) (list
	(if (. wt_two :ready wt_to :nil 0) :t)
	(wt-standing wt_two)))
(while (and (< wt_goes 1000) (. wt_two :ready wt_to :nil 0)) (++ wt_goes))
(assert-true "so however slow the machine it is done" (< 1 wt_goes 1000))
(wt-run wt_two 60)
(assert-true "all of them still, none moving and none dust"
	(and (= (wt-standing wt_two) (length (wt-there wt_two))) (empty? (get :moving wt_two)) (empty? (. wt_two :dusted))))
(assert-true "a section each near it, in its cell" (every (# (>= %0 0)) (third (first (get :masses wt_two)))))
(defq wt_many (wt-standing wt_two))
(assert-true "made ready again there is none to do" (and (not (. wt_two :ready wt_to :nil 100000)) (= wt_many (wt-standing wt_two))))
(assert-true "and the blast breaks it" (> (. wt_two :blast wt_to) 0))

;a blast at one corner of its top opens it and leaves the rest standing
(. wt_one :blast (doubles +double_0 (- wt_y +double_1) +double_0))
(wt-run wt_one 300)
(assert-true "what stood under it still does" (some (lambda ((thing &ignore))
		(and (defq wt_r (elem-get (get :recs wt_one) thing)) (elem-get wt_r +rec_mass)))
	(. (get :world wt_one) :near (doubles wt_x +double_1 wt_z) +double_1 +type_part)))

;its ground storey shot away all round, what stood on it comes down
(each (lambda ((x z)) (. wt_one :blast (doubles (n2d x) +double_1 (n2d z))) (wt-run wt_one 10))
	'((0 0) (6 0) (12 0) (12 4) (12 8) (6 8) (0 8) (0 4) (4 4) (8 4) (0 0) (6 0) (12 0) (12 8) (6 8) (0 8)))
(wt-run wt_one 1200)
(assert-eq "with its ground storey gone none of it stands" 0 (wt-standing wt_one))
(defq wt_mover (. (get :world wt_one) :mover) wt_at (map (# (cat (. wt_mover :place %0))) (wt-there wt_one)))
(assert-true "there is rubble, none of it in the air nor under the ground" (and (nempty? wt_at) (every (# (< +double_-1 (second %0) +wt_high)) wt_at)))
(assert-eq "and none of it moves" 0 (length (get :moving wt_one)))

;a tower on another's roof, whole as it was never hit, (:make-tree)
;finding it stands on that one: the one under it given way, it comes down
;as one, opened into its storeys that fall together, (wreck-drop), not a
;whole cut unopened, each piece falling on its own
(defq wt_stack (Wt-wreck) wt_upper (list +double_0 +double_0 wt_x wt_z wt_y (* wt_y +double_2) +double_1 wt_id))
(. wt_stack :make-tree (list wt_mass wt_upper) (wt-tree (list +double_0 wt_y)))
(assert-eq "it stands on the one under it" (elem-get (first (get :masses wt_stack)) +mass_det) (elem-get (second (get :masses wt_stack)) +mass_low))
(wt-run wt_stack 60)
(each (lambda ((x z)) (. wt_stack :blast (doubles (n2d x) +double_1 (n2d z))) (wt-run wt_stack 10))
	'((0 0) (6 0) (12 0) (12 4) (12 8) (6 8) (0 8) (0 4) (4 4) (8 4) (0 0) (6 0) (12 0) (12 8) (6 8) (0 8)))
(assert-true "its storeys fall together"
	(some (# (and %0 (= (first %0) +rung_storey) (eql (elem-get %0 +rec_state) :falling))) (get :recs wt_stack)))
(wt-run wt_stack 1200)
(assert-eq "and none of either stands" 0 (wt-standing wt_stack))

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
(assert-list-eq "a missile throws some still, and no more move than may" '(:t :t) (list
	(>= (length wt_thrown) 100)
	(<= (length wt_after) +moving_most)))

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
				(assert-list-eq "it is told of once done, and the once, where it was and how far" (list 1 :t (cat wt_low (doubles +double_10))) (list
					(length told)
					(empty? (. wreck :waved))
					(cat (first (first told)) (doubles (second (first told))))))
				(third (first told)))
			(:t (. wreck :blast wt_low +double_10))))
	'(:nil :t)))
(assert-eq "as many as one all at once" (first wt_broke) (second wt_broke))

;a wreck's gravity its own, (:gravity): of the same tower blasted at a
;top corner, what is thrown falls down as built, flies on in space, and
;pulled toward a point, a black hole's, is pulled toward it each step
(defun wt-thrown (gravity &optional pull)
	; (wt-thrown gravity [pull]) -> (wreck pieces vys)
	;the tower blasted with its gravity, the pieces thrown, and their
	;velocities up and down then and 30 steps on, those moving at both
	(defq wreck (Wt-wreck))
	(. wreck :make-tree (list wt_mass) wt_tree)
	(. wreck :gravity gravity pull)
	(. wreck :blast (doubles +double_0 (- wt_y +double_1) +double_0))
	(wt-run wreck 1)
	(defq mover (. (get :world wreck) :mover) pieces (get :moving wreck)
		was (map (# (second (. mover :vel %0))) pieces))
	(wt-run wreck 30)
	(defq now_moving (get :moving wreck) dvy (list))
	(each (# (if (find %0 now_moving) (push dvy (- (second (. mover :vel %0)) %1)))) pieces was)
	(list wreck pieces (/ (reduce (const +) dvy +double_0) (n2d (max 1 (length dvy))))))
(defq wt_down_g (third (wt-thrown +gravity)) wt_space_g (third (wt-thrown (const (doubles +double_0 +double_0 +double_0)))))
(assert-list-eq "thrown down as built, falling faster, in space, flying on" '(:t :t) (list
	(< wt_down_g +double_-2)
	(> wt_space_g +double_-1/2)))
(defq wt_hole (doubles +double_6 (const (n2d 40)) +double_6)
	wt_pulled (first (wt-thrown (const (doubles +double_0 +double_0 +double_0))
		(lambda (p v) (nums-scale (vec-norm (nums-sub wt_hole p)) (const (n2d 20))))))
	wt_pmover (. (get :world wt_pulled) :mover)
	wt_pulls (map (# (nums-dot (elem-get (get :accels wt_pmover) %0) (nums-sub wt_hole (. wt_pmover :place %0))))
		(get :moving wt_pulled)))
;one that has begun to move since the last step has no pull on it yet
(assert-true "pulled, those moving are, toward the hole and none away"
	(and (some (# (> %0 +double_0)) wt_pulls) (every (# (>= %0 +double_0)) wt_pulls)))

;a tower whose floors' leaves are not slabs, drawn as any others: blasted
;and stepped, its batches made, its floors' boxes none
(setq wt_floor_leaf :deck)
(defq wt_decked (Wt-wreck))
(. wt_decked :make-tree (list wt_mass) (wt-tree))
(. wt_decked :blast wt_low +double_10)
(wt-run wt_decked 30)
(assert-true "a tower whose floors are not slabs is drawn, its floors as its walls"
	(and (nempty? (get :batches wt_decked)) (not (first (elem-get (first (get :details wt_decked)) 23)))))

;a wreck with no floor, (:floor), as in space: of the tower blasted low
;on a side, what is thrown falls past where its ground would be and is
;not lost till it is as far under it as it is told
(defclass Wt-space () (Wt-wreck)
	;no ground made
	(defmethod :made (ms) this))
(defq wt_space (Wt-space))
(. wt_space :floor :nil (const (n2d 1000)))
(. wt_space :make-tree (list wt_mass) wt_tree)

(. wt_space :blast wt_low +double_10)
(wt-run wt_space 300)
(defq wt_smover (. (get :world wt_space) :mover))
(assert-true "and what is thrown falls further than it would be lost with one"
	(some (# (< (second (. wt_smover :place %0)) (const (n2d -80)))) (get :moving wt_space)))

;the joined rule, as in space, (:anchors) (wreck-joined-cells): a cell
;held only by being joined to the anchors through cells standing, by two
;ways at least. Of the tower's cells made by hand, anchored by its first
;storey's walls: all held; storey 2 gone, only the two under it; one wall
;cell of it left, that too, all over it hung by one join and torn off;
;two side by side, all over them held again
(defun wt-span (a b)
	; (wt-span a b) -> (a ... b-1)
	(map! (lambda () (+ a (!))) '() 0 (- b a)))
(defun wt-cells (&optional gone kept)
	; (wt-cells [gone kept]) -> count
	;how many cells of the tower are held, the cells gone and those of them
	;kept
	(defq wc (fill (nums) (* wt_floors wt_perim) 0) bc (fill (nums) (* wt_floors wt_n) 0))
	(each (# (if (< %0 (* wt_floors wt_perim)) (elem-set wc %0 -1) (elem-set bc (- %0 (* wt_floors wt_perim)) -1))) (ifn gone '()))
	(each (# (elem-set wc %0 0)) (ifn kept '()))
	(reduce (const +) (wreck-joined-cells wt_perim wt_floors wc bc wt_ni wt_nj (wt-span 0 wt_perim)) 0))
(defq wt_storey2 (cat (wt-span 20 30) (wt-span 72 78)))
(assert-list-eq "joined, all held, a storey gone, only what is under it, one wall of it left, it too, what is over it torn off, two side by side, all over them held" (list (* wt_floors (+ wt_perim wt_n)) (* 2 (+ wt_perim wt_n)) (inc (* 2 (+ wt_perim wt_n))) (- (* wt_floors (+ wt_perim wt_n)) 14)) (list
	(wt-cells)
	(wt-cells wt_storey2)
	(wt-cells wt_storey2 '(23))
	(wt-cells wt_storey2 '(23 24))))

;the walk under it, (wreck-walk): a ring of four, a tail hung off it and
;one alone, anchored by one of the ring and by two, by the tail's end as
;well, by one that is not there; and what is not a graph of cells refused
(defq wt_from (nums 0 2 4 7 9 10 10) wt_to (nums 1 3 0 2 1 3 4 2 0 2))
(assert-list-eq "the walk, hung by one anchor, by two, by the tail too, and by none"
	'((0 0 0 0 0 0) (1 1 1 1 0 0) (1 1 1 1 1 0) (0 0 0 0 0 0))
	(map (# (wreck-walk wt_from wt_to (nums 7 7 7 7 7 7) %0)) (list (nums 0) (nums 0 1) (nums 0 4) (nums))))
(assert-list-eq "the walk, one of the ring gone, and an anchor" '((0 0 0 0 0 0) (0 0 1 1 1 0))
	(map (# (wreck-walk wt_from wt_to (nums 7 -1 7 7 7 7) %0)) (list (nums 0 1) (nums 1 3 4))))
(each (lambda (args) (assert-error "the walk refuses" (apply wreck-walk args) {(wreck-walk from to cells anchors) wrong_types}))
	(list (list (nums 0) (nums) (nums) (nums)) (list (nums 0) (nums) (nums 0) (nums)) (list (nums 0 2) (nums 0) (nums 0) (nums))
		(list (nums 1 0) (nums 0) (nums 0) (nums)) (list (nums 0 1) (nums 1) (nums 0) (nums)) (list (nums 0 0) (nums) (nums 0) (nums 1))
		(list (nums 0 0) (nums) (list 0) (nums))))

;the tower in space, storey 2's walls blasted all round: rigged, what is
;under the cut stands on its foot and what is over it falls; hung from
;its top storey's walls, joined, what is under it goes, what is over it
;held, storey 2's floor hung from the walls over it
(defclass Wt-hung () (Wt-space)
	(defmethod :anchors (mass) (wt-span (* (dec wt_floors) wt_perim) (* wt_floors wt_perim))))
(defun wt-cut (wreck)
	; (wt-cut wreck) -> (count ...)
	;the tower in space cut round its storey 2, how many of each storey's
	;cells stand after
	(. wreck :floor :nil (const (n2d 1000)))
	(. wreck :make-tree (list wt_mass) wt_tree)
	(each (lambda ((x z))
			(. wreck :blast (doubles (n2d x) (const (n2d 7.5)) (n2d z)) +double_3)
			(wt-run wreck 1))
		'((0 0) (4 0) (8 0) (12 0) (12 4) (12 8) (8 8) (4 8) (0 8) (0 4)))
	(wt-run wreck 90)
	(bind '(& & wcells bcells &ignore) (first (get :masses wreck)))
	(map! (lambda ()
			(defq j (!) c 0)
			(times wt_perim (if (/= (elem-get wcells (+ (* j wt_perim) (!))) -1) (++ c)))
			(times wt_n (if (/= (elem-get bcells (+ (* j wt_n) (!))) -1) (++ c)))
			c)
		'() 0 wt_floors))
(assert-list-eq "cut round, rigged, what is under it stands" '(16 16 0 0 0 0) (wt-cut (Wt-space)))
(assert-list-eq "hung and joined, what is over it" '(0 0 6 16 16 16) (wt-cut (Wt-hung)))

;the pull of a turning frame, (wreck-spin-pull): a ring 800 m out from
;its axis turning for 1 g, still there it is pulled out at 1 g, and
;moving along the ring with its turn, it is pulled more out still, and
;moving out across the turn, back along it
(defq wt_ring (wreck-spin-pull (const (n2d 0.1107)) (const (doubles +double_0 (n2d 825) +double_0)) (const (doubles +double_0 +double_0 +double_1)))
	wt_still (wt_ring (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_0 +double_0 +double_0)))
	wt_along (wt_ring (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_10 +double_0 +double_0)))
	wt_out (wt_ring (const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_0 +double_-10 +double_0))))
(assert-list-eq "a ring's pull, still, is out at about 1 g, and none along nor across, moving along, pulled across it, moving out, pulled along" '(:t :t :t :t) (list
	(< (const (n2d -10.2)) (second wt_still) (const (n2d -9.9)))
	(and (= (first wt_still) +double_0) (= (third wt_still) +double_0) :t)
	(/= (second wt_along) (second wt_still))
	(/= (first wt_out) +double_0)))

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
;from above, a leaf or one shorter than (:aim_small) looked past, a
;section met
(defq wt_small 0 wt_big 0 wt_down (doubles +double_0 +double_-1 +double_0) wt_world (get :world wt_wreck))
(each (lambda (rec)
		(when (and rec (not (elem-get rec +rec_mass)) (eql (elem-get rec +rec_state) :still))
			(defq at (nums-add (. (. wt_world :mover) :place (!)) (doubles +double_0 +double_10 +double_0))
				top (. wt_world :cast at wt_down +double_10 +double_0 (const (bit-mask +type_part +type_ground +type_whole))))
			(when (and top (= (first top) (!)))
				(defq past (. wt_wreck :aim at wt_down +double_10 :t))
				(if (or (= (first rec) +rung_leaf) (< (reduce max (elem-get rec +rec_dims)) (. wt_wreck :aim_small)))
					(if (or (not past) (> (first past) (second top))) (++ wt_small) (setq wt_small -1000))
					(if (and past (= (first past) (second top))) (++ wt_big) (setq wt_big -1000))))))
	(get :recs wt_wreck))
(assert-list-eq "a missile flies past a small piece, and meets one as big as a section" '(:t :t) (list
	(> wt_small 0)
	(> wt_big 0)))

(assert-true "a wreck keeps what it draws, not all it made" (< 0 (wt-had wt_render) (get :made wt_render)))
(. wt_wreck :unmesh)
(assert-eq "and once done with, none" 0 (wt-had wt_render))

;boxes in line, end to end and alike, joined into one, (wreck-join): of
;a wall three by two, along it alone or both ways, but not one of
;another kind, nor over a gap; one turned along its own way
(defq wt_boxes (list))
(times 6 (push wt_boxes (wreck-inst (doubles (n2d (% (!) 3)) (n2d (/ (!) 3)) +double_0) (quat-unity) (const (doubles +double_1 +double_1 +double_1/2)) +double_1 wt_id
	(doubles (n2d (% (!) 3)) (n2d (/ (!) 3)) +double_0) +double_0 +double_0 +double_0 +double_0)))
(assert-list-eq "a wall's boxes joined along it are its rows" (list +double_3 +double_3) (map (# (elem-get %0 +inst_sx)) (wreck-join wt_boxes '(0))))
(defq wt_one_box (wreck-join wt_boxes '(0 1)))
(assert-list-eq "as big as all of them, where the first was" (doubles +double_0 +double_0 +double_0 +double_3 +double_2 +double_1/2)
	(cat (slice (first wt_one_box) +inst_x (+ +inst_z 1)) (slice (first wt_one_box) +inst_sx (+ +inst_sz 1))))
(assert-true "those it was given as they were" (every (# (= (elem-get %0 +inst_sx) +double_1)) wt_boxes))
(assert-list-eq "one of another kind is let be, and one over a gap" '(2 2) (list
	(length (wreck-join (cat (slice wt_boxes 0 2) (list (progn (defq wt_b (cat (third wt_boxes))) (elem-set wt_b +inst_kind +double_2) wt_b))) '(0)))
	(length (wreck-join (list (first wt_boxes) (third wt_boxes)) '(0)))))
(defq wt_spun (quat-axis-angle (doubles +double_0 +double_0 +double_1) (const (n2d 0.7))))
(assert-list-eq "those turned along their own way" (list +double_3)
	(map (# (elem-get %0 +inst_sx)) (wreck-join (map! (# (wreck-inst (quat-vec3-rot wt_spun (slice %0 0 3)) wt_spun (slice %0 +inst_sx (+ +inst_sz 1)) +double_1 wt_id
		(slice %0 0 3) +double_0 +double_0 +double_0 +double_0)) (list wt_boxes) 0 3) '(0))))

;a mass given its look while whole is drawn as that, and by its leaves
;once it has lost something
(defq wt_looked (wt-tree) wt_look (nums-convert (first wt_one_box) (floats)) wt_seen (Wt-wreck)
	wt_drawn (lambda (w) (reduce (# (+ %0 (/ (length (second %1)) +inst_size))) (get :batches w) 0)))
(push (first (elem-get wt_looked 3)) (list (list "box" wt_look)))
(. wt_seen :make-tree (list wt_mass) wt_looked)
(wt-run wt_seen 2)
(assert-eq "a mass whole is drawn as its look" 1 (wt_drawn wt_seen))
(. wt_seen :blast (doubles +double_6 +double_4 +double_0) +double_3)
(wt-run wt_seen 2)
(assert-true "one that lost a wall by its leaves" (> (wt_drawn wt_seen) (* wt_floors wt_perim)))

;a section loose hit at its corner, further from its middle than the blast
;breaks, broken as it is what was hit, not only pushed
(defq wt_hit_one (Wt-wreck))
(. wt_hit_one :make-tree (list wt_mass) wt_tree)
(. wt_hit_one :blast wt_low +double_7)
(defq wt_one_loose (some (# (and (= (first (elem-get (get :recs wt_hit_one) %0)) +rung_wall) %0)) (get :moving wt_hit_one)))
(defq wt_one_rec (elem-get (get :recs wt_hit_one) wt_one_loose) wt_one_mover (. (get :world wt_hit_one) :mover))
(. wt_hit_one :blast (nums-add (. wt_one_mover :place wt_one_loose) (quat-vec3-rot (slice (elem-get (get :spins wt_one_mover) wt_one_loose) +whirl_turn_first +whirl_size)
	(nums-scale (elem-get wt_one_rec +rec_dims) +double_1/2))) +double_3)
(assert-true "hit at its corner is broken" (nql wt_one_rec (elem-get (get :recs wt_hit_one) wt_one_loose)))

;what comes loose of one taken by another, in whose world it stands, turned
;and going: where it was there, going as it went and as that goes, drawn
;apart, by the same leaves, and room for no more than are loose of both
(defq wt_giver (Wt-wreck) wt_taker (Wt-wreck) wt_frame (list (const (doubles (n2d 100) (n2d 200) (n2d 300))) (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_1))
	wt_vel (doubles +double_1 +double_2 +double_3) wt_round (doubles +double_0 +double_1/2 +double_0)
	wt_gm (. (get :world wt_giver) :mover) wt_tm (. (get :world wt_taker) :mover)
	wt_stood (lambda (w) (reduce (# (if (and %1 (elem-get %1 +rec_mass)) (inc %0) %0)) (get :recs w) 0))
	wt_walls (lambda (w) (length (. (get :mirrored w) :tolist)))
	wt_out (lambda (p) (nums-add (first wt_frame) (quat-vec3-rot (second wt_frame) p)))
	wt_insts (lambda (batches) (reduce (# (+ %0 (/ (length (second %1)) +inst_size))) batches 0)))
(. wt_giver :make-tree (list wt_mass) wt_tree)
(.-> wt_giver (:beside wt_taker) (:stand_in (get :world wt_taker) 0x1000000 wt_frame +type_wt_post))
(assert-eq "whole, it is no wall there till it is said to be" 0 (wt_walls wt_giver))
(. wt_giver :stand_open 0)
(assert-eq "then one" 1 (wt_walls wt_giver))
(. wt_giver :blast wt_low +double_7)
(assert-eq "and none for what does not" (wt_stood wt_giver) (wt_walls wt_giver))
(defq wt_goes (get :moving wt_giver) wt_were (map (# (cat (. wt_gm :place %0))) wt_goes) wt_went (map (# (cat (. wt_gm :vel %0))) wt_goes)
	wt_leaves (wt_insts (. (. wt_giver :batches) :draws '() '() '() '() '())))
(. wt_taker :take_loose wt_giver 1 :one wt_frame wt_vel wt_round (first wt_frame))
(defq wt_took (get :moving wt_taker))
(assert-list-eq "some of it loose, and all of that taken" (list :t 0 (length wt_were)) (list (nempty? wt_were) (length (get :moving wt_giver)) (length wt_took)))
(assert-list-eq "each where it was, going as it went, and as what it was of goes" '(:t :t) (list
	(if (every (# (< (vec-dist (. wt_tm :place %0) (wt_out %1)) +wt_same)) wt_took wt_were) :t)
	(if (every (# (< (vec-dist (. wt_tm :vel %0)
		(nums-add (quat-vec3-rot (second wt_frame) %1) (nums-add wt_vel (vec-cross-3d wt_round (nums-sub (. wt_tm :place %0) (first wt_frame))))))
	+wt_same)) wt_took wt_went) :t)))
(. wt_taker :batches)
(assert-list-eq "drawn apart from its own, by leaves of its own, none of another's" '(:t :t) (list
	(and (empty? (get :batches wt_taker)) (nempty? (. (get :batches_from wt_taker) :find :one)) :t)
	(and (empty? (. wt_taker :draws '() '() '() '() '() :nil :nil :two))
	(nempty? (. wt_taker :draws '() '() '() '() '() :nil :nil :one)) :t)))
(each (# (. wt_taker :break %0)) (cat (get :moving wt_taker)))
(assert-true "broken there it is its leaves" (some (# (= (first (elem-get (get :recs wt_taker) %0)) +rung_leaf)) (get :moving wt_taker)))
(. wt_taker :batches)
(assert-true "and they are drawn with it" (and (empty? (get :batches wt_taker)) (nempty? (. (get :batches_from wt_taker) :find :one))))
(. wt_giver :stand_out)
(assert-list-eq "it stands there no more" '(0 0) (list (wt_walls wt_giver) (length (. (get :world wt_taker) :near (wt_out (doubles +double_0 +double_6 +double_4)) (const (n2d 40)) (bit-mask +type_wt_post)))))

;one within a world of an app's own, whose metre is so many units, and what is
;of no building put loose in it, whole, till it is broken
(defq +wt_unit (n2d 40) +wt_soft (n2d 150) +wt_hard (n2d 900) wt_world (Physics (doubles +double_0 +double_0 +double_0) (const (n2d 16))) wt_shared (Wreck :nil 0 :nil :nil wt_world) wt_metres (Wreck :nil 0)
	wt_of (# (elem-get (get :tuned %0) (- %1 +mk_tuned_first))))
(.-> wt_shared (:scale +wt_unit +double_1/8 +wt_soft +wt_hard) (:floor :things (const (n2d 256))))
(assert-true "a speed is so many units, a share of a second is not" (and (= (wt_of wt_shared +mk_settle_speed) (* (wt_of wt_metres +mk_settle_speed) +wt_unit))
	(= (wt_of wt_shared +mk_rest_for) (wt_of wt_metres +mk_rest_for)) (= (wt_of wt_shared +mk_prop_cos) (wt_of wt_metres +mk_prop_cos))))
(assert-list-eq "and how hard a land breaks what is as it was said" (doubles +wt_hard +wt_soft) (slice (get :tuned wt_shared) 1 3))
(defq wt_kind (. wt_shared :mass wt_tree) wt_turn (quat-axis-angle (doubles +double_0 +double_1 +double_0) (const (n2d 0.7))) wt_place (doubles (const (n2d 500)) (const (n2d 300)) (const (n2d 200)))
	wt_loose (. wt_shared :loose wt_kind (cat wt_place) wt_turn 7) wt_other (. wt_shared :loose wt_kind (doubles +double_0 +double_0 +double_0) (quat-unity) 8))
(assert-list-eq "two of one kind are two things, asleep, and none of its kind is drawn as if it stood" (list :t :done) (list
	(if (every (# (. wt_world :asleep? %0)) (list wt_loose wt_other)) :t)
	(last (elem-get (get :details wt_shared) wt_kind))))
(. wt_shared :break wt_loose)
(defq wt_recs (get :recs wt_shared) wt_parts (get :moving wt_shared) wt_middle (nums-scale (doubles wt_x wt_y wt_z) +double_1/2))
(assert-list-eq "broken it is its sections, that know what they are of, and the other is whole" (list (* wt_floors (+ wt_perim wt_n)) :t :t)
	(list (length wt_parts) (every (# (= (elem-get (elem-get wt_recs %0) +rec_id) 7)) wt_parts) (. wt_world :asleep? wt_other)))
(assert-true "each where it was in it, as that was turned" (every (# (< (vec-dist (. (. wt_world :mover) :place %0)
	(nums-add wt_place (quat-vec3-rot wt_turn (nums-sub (elem-get (elem-get wt_recs %0) +rec_origin) wt_middle)))) +wt_same)) wt_parts))

;torn round a place, past what a blast there broke, (:tear): nothing where it
;is to reach nowhere, a whole storey past the middle ring, patches of one
;nearer, no more than asked
(setq wt_floor_leaf :slab)
(defq wt_torn (Wt-wreck) wt_tear_at (doubles +double_6 (const (n2d 7.5)) +double_0) wt_tear (lambda (mid far few) (. wt_torn :tear wt_tear_at +double_0 mid far few)))
(defun wt-rung (wreck rung)
	; (wt-rung wreck rung) -> (thing ...)
	;what is loose of a rung, or a group of them
	(filter (# (find (first (elem-get (get :recs wreck) %0)) rung)) (get :moving wreck)))
(. wt_torn :make-tree (list wt_mass) wt_tree)
(assert-list-eq "torn: nowhere none, far off a storey, nearer two patches, as many as asked" '((0 0 0) (1 1 0) (2 1 2))
	(map (lambda ((mid far few)) (cat (list (wt_tear (n2d mid) (n2d far) few)) (map (# (length (wt-rung wt_torn (list %0)))) (list +rung_storey +rung_patch))))
		'((0 0 4) (0 10 4) (10 10 2))))
(defq +wt_fits (n2d 0.7))
;a patch, wall and floor, met by boxes that fit it, all of them in the one it
;had, and no more than seven tenths of that
(assert-list-eq "a patch loose is of boxes that fit it" '() (filter (lambda (thing)
		(defq world (get :world wt_torn) collide (. world :collide) dims (elem-get (elem-get (get :recs wt_torn) thing) +rec_dims) bodies (. collide :bodies thing))
		(bind '(lo hi) (. world :aabb thing))
		(nand (> (length bodies) 1) (every (const <=) (nums-sub hi lo) dims)
			(< (reduce (# (+ %0 (* +double_8 (reduce (const *) (rest (. collide :bound %1)))))) bodies +double_0) (* (reduce (const *) dims) +wt_fits))))
	(wt-rung wt_torn (list +rung_patch))))

;what is loose drawn in to a place, (:draw_in): a whole broken as it comes
;near, not before, and counted, near, as all its parts
(defq wt_wholes (# (length (wt-rung %0 (list +rung_mass +rung_storey +rung_patch)))))
(. wt_torn :draw_in (nums-add wt_tear_at (doubles +double_0 +wt_far +double_0)) +double_1 (* +double_3 +wt_far) +double_1 +wt_dt :nil +double_1)
(assert-list-eq "drawn from far off a whole is whole yet, all its parts counted" '(3 36) (list (wt_wholes wt_torn) (get :drawn wt_torn)))
(times 20 (. wt_torn :draw_in wt_tear_at +double_1/10 +wt_far +double_0 +wt_dt :nil +wt_off))
(assert-eq "come near it is broken" 0 (wt_wholes wt_torn))

;let go of as an eye sees it, (:looked) (:clear_far): by how far off it is
;for its size, and so many more if there are too many
(defq wt_swept (Wt-wreck) wt_eye (doubles +double_0 +double_0 +double_0) wt_sees (lambda (p) :t) +wt_never (n2d 1000000))
(. wt_swept :make-tree (list wt_mass) wt_tree)
(. wt_swept :blast wt_low +double_7)
(. wt_swept :tear (doubles +double_6 (const (n2d 13)) +double_0) +double_0 +double_0 +double_10 4)
(defq wt_loose (# (length (get :moving wt_swept))) wt_had (wt_loose))
(defun wt-far-of ()
	; (wt-far-of) -> ((far thing) ...)
	;the small things loose, the furthest first
	(sort (map (# (list (vec-dist (. (. (get :world wt_swept) :mover) :place %0) wt_eye) %0)) (wt-rung wt_swept (list +rung_leaf +rung_wall +rung_floor)))
		(lambda (a b) (if (> (first a) (first b)) -1 1))))
(assert-eq "not told how it is seen, none goes" 0 (. wt_swept :clear_far +double_0 +double_0 5))
(. wt_swept :looked (lambda (p size) (list (vec-dist p wt_eye) (apply wt_sees (list p)))))
(assert-eq "nor what is near for its size" 0 (. wt_swept :clear_far +wt_never +wt_never 0))
;as it looks it counts them: how many of each rung, and what they may yet come
;to, the storey as many as the parts it is of
(assert-list-eq "what is loose is counted, of each rung and in parts" (list (map! (# (length (wt-rung wt_swept (list (!))))) '() 0 (inc +rung_size)) (+ (dec wt_had) wt_perim wt_n))
	(list (get :levels wt_swept) (get :could_be wt_swept)))
(defq wt_far (wt-far-of))
(. wt_swept :dusted)
(assert-list-eq "three too many, in view, are the three furthest of the small, a puff each" (list 3 3 (sort (map! (const second) (list wt_far) 3) (const -)))
	(list (. wt_swept :clear_far +wt_never +wt_never 3) (length (. wt_swept :dusted)) (sort (map (const second) (wt-far-of)) (const -))))
;the nearest of them out of view
(defq wt_near (second (last (wt-far-of))))
(setq wt_sees (lambda (p) (nql p (. (. (get :world wt_swept) :mover) :place wt_near))))
(. wt_swept :clear_far +wt_never +wt_never 1)
(assert-list-eq "what is out of view goes before what is further, with no dust" '(:nil 0) (list (find wt_near (get :moving wt_swept)) (length (. wt_swept :dusted))))
(setq wt_sees (lambda (p) :nil) wt_had (wt_loose))
(assert-eq "how far is too far in view is not how far out of it" 0 (. wt_swept :clear_far +wt_never +double_0 0))
(times 9 (. wt_swept :clear_far +double_0 +wt_never 0))
(assert-list-eq "too far off and out of view all go, with no dust" '(0 0) (list (wt_loose) (length (. wt_swept :dusted))))
;a whole only once it is both far off, for no more than +clear_whole, and out of view
(defq wt_kept (Wt-wreck) wt_whole_at '((5000 :t) (390 :nil) (410 :nil)))
(. wt_kept :make-tree (list wt_mass) wt_tree)
(. wt_kept :tear wt_tear_at +double_0 +double_0 +double_10 4)
(assert-list-eq "a whole far off but seen stays, and one not seen but near, till it is both" '(1 1 0) (map (lambda ((off sees))
		(.-> wt_kept (:looked (lambda (& &) (list (n2d off) sees))) (:clear_far +wt_far +wt_never 0))
		(wt_wholes wt_kept))
	wt_whole_at))

;what an app has spared, (:spare), in view stays however far off, and goes the
;last of all when there are too many; out of view as the rest do
(setq wt_brick "brick")
(defq wt_spares (Wt-wreck) wt_sees_it :t wt_of_brick (lambda () (filter (# (some (lambda ((key &ignore)) (eql key "brick")) (wreck-groups wt_spares (elem-get (get :recs wt_spares) %0)))) (get :moving wt_spares))))
(.-> wt_spares (:spare '("brick")) (:make-tree (list wt_mass) (wt-tree))
	(:looked (lambda (p size) (list (vec-length p) wt_sees_it))))
(. wt_spares :blast wt_low +double_7)
(setq wt_brick "box")
(defq wt_bricks (length (wt_of_brick)) wt_others (- (length (get :moving wt_spares)) wt_bricks))
(. wt_spares :clear_far +wt_never +wt_never wt_others)
(assert-list-eq "too many, all go but what is spared" (list :t :t wt_bricks wt_bricks) (list (> wt_bricks 1) (> wt_others 0) (length (wt_of_brick)) (length (get :moving wt_spares))))
(times 9 (. wt_spares :clear_far +double_0 +double_0 0))
(defq wt_in_view (length (get :moving wt_spares)))
(. wt_spares :clear_far +wt_never +wt_never 1)
(defq wt_one_more (length (get :moving wt_spares)))
(setq wt_sees_it :nil)
(times 9 (. wt_spares :clear_far +double_0 +wt_never 0))
(assert-list-eq "far off in view none of it goes, one more too many one does, and out of view all" (list wt_bricks (dec wt_bricks) 0)
	(list wt_in_view wt_one_more (length (get :moving wt_spares))))

;what stands, (:stood), counted a mass a call in turn, right once round; of two
;masses, one on the other, shot where they meet. Then the upper falling in
;to a place, (:crush): none of it stands, no more loose than there is room
;for, the rest gone, and nothing of the other touched
(defq wt_pair (Wt-wreck))
(. wt_pair :make-tree (list wt_mass wt_upper) (wt-tree (list +double_0 wt_y)))
(defq wt_all (. wt_pair :stood))
(. wt_pair :blast (doubles +double_0 wt_y +double_0) +double_7)
(defq wt_now_stand (map (# (. wt_pair :standing %0)) '(0 1)) wt_each (/ wt_all 2))
(assert-list-eq "what stands is counted a mass at a time, and one alone if asked, and what each was built of" (list (* 2 wt_floors (+ wt_perim wt_n)) wt_each (+ wt_each (second wt_now_stand)) (apply (const +) wt_now_stand) (second wt_now_stand))
	(list wt_all (. wt_pair :parts 0) (. wt_pair :stood) (. wt_pair :stood) (. wt_pair :stood '(1))))
(assert-true "both had lost some" (every (# (< %0 wt_each)) wt_now_stand))
(defq wt_eaten 0 wt_goes 0 wt_pair_were (cat (get :moving wt_pair)))
(while (and (< (++ wt_goes) 100) (defq wt_part (. wt_pair :crush 1 (doubles +double_0 +wt_far +double_0) +double_10 8 (+ (length wt_pair_were) 5))))
	(setq wt_eaten (+ wt_eaten wt_part)))
(defun wt-parts (wreck thing)
	; (wt-parts wreck thing) -> num
	;how many parts a thing is of, a storey or a patch those in it
	(defq rec (elem-get (get :recs wreck) thing))
	(if (within (first rec) +rung_whole) (length (elem-get (elem-get rec +rec_slot) +whole_parts)) 1))
(defq wt_pair_off (filter (# (not (find %0 wt_pair_were))) (get :moving wt_pair)))
(assert-list-eq "a mass crushed, five things of it loose as there was room for, the rest gone, the other as it was" (list 0 5 (second wt_now_stand) (first wt_now_stand))
	(list (. wt_pair :standing 1) (length wt_pair_off) (reduce (# (+ %0 (wt-parts wt_pair %1))) wt_pair_off wt_eaten) (. wt_pair :standing 0)))

;a mass that is sheltered, (:shelter), is broken by no blast, nor torn, till it
;is not
(defq wt_shield (Wt-wreck) wt_harm (lambda (ds) (. wt_shield :shelter ds) (list (. wt_shield :blast wt_low +double_7) (. wt_shield :tear wt_tear_at +double_0 +double_10 +double_10 2))))
(. wt_shield :make-tree (list wt_mass) wt_tree)
(assert-list-eq "sheltered, no blast and no tear breaks it" '(0 0) (wt_harm '(0)))
(assert-true "and sheltered no more both do" (every (# (> %0 0)) (wt_harm '())))

;a tree made flat moved is the one made there, (wreck-tree-moved)
(defun wt-numbers (tree)
	; (wt-numbers tree) -> doubles
	;all the numbers of a tree made flat
	(reduce (lambda (out part) (cond ((and (nums? part) (nempty? part)) (cat out (nums-convert part (doubles)))) ((num? part) (push out (n2d part))) (out))) (flatten tree) (doubles)))
(bind '(wt_here wt_there) (map (lambda (base) (first (elem-get (wt-tree (list base)) 3))) (list +double_0 wt_y)))
(assert-true "a tree moved is the one made there" (progn
	(defq a (wt-numbers (wreck-tree-moved wt_here (doubles +double_0 wt_y +double_0) +double_0)) b (wt-numbers wt_there))
	(and (= (length a) (length b)) (< (reduce (const max) (nums-abs (nums-sub a b))) (const (n2d 0.001))))))
