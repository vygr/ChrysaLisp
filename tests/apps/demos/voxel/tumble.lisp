;assures apps/demos/voxel/tumble
(report-header "Voxel's things that fall: what comes to rest on a world of leaves, and what is sent of it")
(import "apps/demos/voxel/tumble.inc")

(defq +vt_dt (recip (n2d 60)) +vt_drop 40
	;a ball, a block, one cut, one of two run together, a hollow one and a baluster
	*vt_shapes* (list
		(list (nest-shape (nest-part +nest_kind_ball +vox_mat_brass '(3 0 0))) :ball)
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_marble '(3 3 3) '(0 0 0) :nil :nil :nil 0.4)) :thing)
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_walnut '(3 3 3) '(0 0 0) :nil :nil :nil 0.4)
			(nest-part +nest_kind_ball +vox_mat_brass '(3 0 0) '(3 3 3) +nest_join_cut)
			(nest-part +nest_kind_rod +vox_mat_marble '(1.2 5 0) '(0 0 0) +nest_join_cut)) :thing)
		(list (nest-shape (nest-part +nest_kind_ball +vox_mat_lacquer '(2.4 0 0) '(-1.8 0 0))
			(nest-part +nest_kind_ball +vox_mat_marble '(2.4 0 0) '(1.8 0 0) +nest_join_melt 1.5)) :thing)
		(list (nest-shape (nest-part +nest_kind_ball +vox_mat_chrome '(3.6 0 0))
			(nest-part +nest_kind_ball +vox_mat_brass '(0 0 0) '(0 0 0) +nest_join_shell 0.4)
			(nest-part +nest_kind_box +vox_mat_brass '(1.6 1.6 9) '(0 0 0) +nest_join_cut)
			(nest-part +nest_kind_box +vox_mat_brass '(9 1.6 1.6) '(0 0 0) +nest_join_cut)) :ball)
		(list (nest-shape (nest-part +nest_kind_cone +vox_mat_walnut '(1.6 1.2 0.9) '(0 -4.8 0))
			(nest-part +nest_kind_ellipsoid +vox_mat_walnut '(1.7 2.6 1.7) '(0 -2 0) +nest_join_melt 0.8)
			(nest-part +nest_kind_cone +vox_mat_walnut '(0.9 3.5 0.7) '(0 2 0) +nest_join_melt 0.8)
			(nest-part +nest_kind_ring +vox_mat_brass '(0.9 0.35 0) '(0 1.2 0))
			(nest-part +nest_kind_ball +vox_mat_walnut '(1.5 0 0) '(0 4.9 0) +nest_join_melt 0.5)) :thing)))
(defun vt-some (n)
	; (vt-some num) -> double
	;up to so far either way
	(rnd-between (n2d (neg n)) (n2d n)))
(defun vt-drop (tumble eye forward right up)
	; (vt-drop tumble eye forward right up)
	;so many let go in the open ahead of a place
	(. tumble :make_room +vt_drop)
	(times +vt_drop
		(defq which (% (!) (length *vt_shapes*))
			place (reduce (# (nums-add %0 (nums-scale %1 (vt-some 16)))) (list forward right up) (nums-add eye (nums-scale forward (const (n2d 44))))))
		(when (. tumble :open? place)
			(defq thing (. tumble :put which place (quat-unit (doubles (vt-some 1) (vt-some 1) (vt-some 1) +double_1)) (nums-scale forward (const (n2d 50)))))
			(times 3 (elem-set (elem-get thing +tumbled_spin) (!) (vt-some 3))))))
(defun vt-at (x y z)
	; (vt-at num num num) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))
(defun vt-world (tumble falls &rest leaves)
	; (vt-world tumble falls (shape at) ...) -> tumble
	;in a world of those leaves
	(defq scenery (. tumble :scenery))
	(each (lambda ((shape at)) (. scenery :put (. scenery :shape shape) at)) leaves)
	(. tumble :world scenery falls))
(defun vt-sent (tumble run at)
	; (vt-sent tumble run at) -> num
	;a number of a run as it is sent, on from where its things are
	(defq to (first (second (. tumble :reads))) head (* run +nest_run_size +int_size))
	(buf-get to (* (+ at (n2i (buf-get to (+ head (* +nest_run_things +int_size)) +type_float))) +int_size) +type_float))
(defun vt-rows (tumble run)
	; (vt-rows tumble run) -> num
	;how many rows a run has
	(n2i (buf-get (first (second (. tumble :reads))) (* (+ (* run +nest_run_size) +nest_run_count) +int_size) +type_float)))

;a floor with a ball of stone half in it, and things let go over that
(defq vt_floor (list (nest-shape (nest-part +nest_kind_box +vox_mat_marble '(64 16 64))) (vt-at 64 16 64)) vt_dome (list (nest-shape (nest-part +nest_kind_ball +vox_mat_marble '(14))) (vt-at 64 32 64)))
(defq vt_things (Tumble *vt_shapes*) vt_eye (vt-at 64 124 64) vt_down (doubles +double_0 +double_-1 +double_0)
	vt_right (doubles +double_1 +double_0 +double_0) vt_up (doubles +double_0 +double_0 +double_1))
(assert-eq "in no world none are thrown" 0 (progn (. vt_things :fire 0 vt_eye vt_down) (. vt_things :count)))
(vt-world vt_things :t vt_floor vt_dome)
(assert-list-eq "what is still is a tree of its own, and with nothing loose no other" '(3 0) (list (vt-rows vt_things +nest_in_still) (vt-rows vt_things +nest_in_moves)))
(vt-drop vt_things vt_eye vt_down vt_right vt_up)
(assert-eq "all of them in the open are" +vt_drop (. vt_things :count))
(times 240 (. vt_things :step +vt_dt))
(times 480 (. vt_things :step +vt_dt))
;what is not a ball, that may roll off it, nor has slid off an edge of it
(defq vt_boxes (filter (# (and (= (elem-get %0 +tumbled_round) +double_0) (every (lambda (k) (< +double_0 (elem-get (elem-get %0 +tumbled_at) k) (const (n2d 128)))) '(0 2)))) (get :things vt_things))
	vt_high (map (# (second (elem-get %0 +tumbled_at))) vt_boxes))
(assert-true "all that does not roll comes to rest on it, none through it nor in the air" (every (# (< (const (n2d 24)) %0 (const (n2d 64)))) vt_high))
(assert-true "most of those sleep" (> (* 2 (length (filter (# (. vt_things :resting? %0)) vt_boxes))) (length vt_boxes)))
(defq vt_gen (second (second (. vt_things :reads))) vt_buf (first (second (. vt_things :reads))))
(. vt_things :send vt_eye)
(assert-true "they are sent anew each time, by turns" (and (= (second (second (. vt_things :reads))) (inc vt_gen)) (nql vt_buf (first (second (. vt_things :reads))))))
(assert-eq "a tree of all there are" (dec (* 2 (. vt_things :count))) (vt-rows vt_things +nest_in_moves))
(assert-list-eq "each where it is" (map (const n2f) (elem-get (last (get :things vt_things)) +tumbled_at))
	(map (# (n2f (vt-sent vt_things +nest_in_moves (+ (* (dec (. vt_things :count)) +nest_thing_size) %0)))) '(0 1 2)))
(times 12 (vt-drop vt_things vt_eye vt_down vt_right vt_up))
(assert-true "never more than so many" (<= (. vt_things :count) +thrown_most))

;in space nothing falls
(vt-world vt_things :nil vt_floor)
(assert-eq "another world, and the last one's are gone" 0 (. vt_things :count))
(vt-drop vt_things vt_eye vt_down vt_right vt_up)
(defq vt_highs (# (reduce (const +) (map (# (second (elem-get %0 +tumbled_at))) (get :things vt_things)))) vt_was (vt_highs))
(times 6 (. vt_things :step +double_0))
(assert-eq "and held still it does not move" vt_was (vt_highs))

(. vt_things :show 0 (vt-at 100 1000 100))
(. vt_things :step +vt_dt)
(assert-eq "one that is only seen is there with them" (inc +vt_drop) (. vt_things :count))

;past the edge of it there is nothing to land on
(vt-world vt_things :t vt_floor)
(. vt_things :fire 0 (vt-at 300 100 64) (nums-scale vt_down (const (n2d 300))))
(times 60 (. vt_things :step +vt_dt))
(assert-eq "one that falls past it is let go of, once it is far under" 0 (. vt_things :count))
(assert-eq "and none is thrown from in what is there" 0 (progn (. vt_things :fire 0 (vt-at 64 20 64) vt_right) (. vt_things :count)))

;held still no time goes by, so what is on its way does not come to rest in the air
(. vt_things :fire 0 (vt-at 64 200 64) vt_right)
(times (* 2 +tumble_quiet) (. vt_things :step +double_0))
(assert-true "held in the air, it is on its way still" (notany (# (. vt_things :resting? %0)) (get :things vt_things)))
(assert-list-eq "and goes on when let" '(:t) (map (# (< (second (elem-get %0 +tumbled_at)) (const (n2d 200)))) (progn (times 10 (. vt_things :step +vt_dt)) (get :things vt_things))))

;a ball let fall on a cone rolls off it, and does not lie on the box round that
(defq vt_cones (Tumble (list (list (nest-shape (nest-part +nest_kind_ball +vox_mat_chrome '(8))) :ball)
	(list (nest-shape (nest-part +nest_kind_cone +vox_mat_slate '(40 26 1))) :solid))))
(vt-world vt_cones :t vt_floor)
(defq vt_cone (. vt_cones :put 1 (vt-at 64 58 64)))
(times 240 (. vt_cones :step +vt_dt))
(assert-true "a cone stands where it is put" (< (vec-dist (elem-get vt_cone +tumbled_at) (vt-at 64 58 64)) +double_2))
(defq vt_rolled (map (lambda ((x z)) (. vt_cones :put 0 (vt-at (+ 64 x) 104 (+ 64 z)))) '((14 0) (-10 9) (20 -20) (0 -30))))
(times 600 (. vt_cones :step +vt_dt))
(assert-list-eq "balls let fall on it are on the floor" '() (filter (# (> (second (elem-get %0 +tumbled_at)) (const (n2d 41)))) vt_rolled))
(. vt_cones :hold vt_cone :t)
(assert-eq "held, it is met by nothing" 0 (length (. (. (get :physics vt_cones) :collide) :bodies (first vt_cone))))
(. vt_cones :hold vt_cone :nil)
(assert-true "and let go of it is met by all it was" (> (length (. (. (get :physics vt_cones) :collide) :bodies (first vt_cone))) 12))

;what is heard: a ball that falls on the floor, once it is there, and then no more once it rests
(vt-world vt_things :t vt_floor)
(. vt_things :fire 0 (vt-at 64 100 64) vt_down)
(defq vt_loud (map (lambda (_) (length (progn (times 4 (. vt_things :step +vt_dt)) (. vt_things :heard)))) (str-alloc 200)))
(assert-eq "one in the air is not heard" 0 (reduce (const +) (slice vt_loud 0 8)))
(assert-true "it is as it lands, and is quiet once it lies still" (and (> (reduce (const +) vt_loud) 0) (= (reduce (const +) (slice vt_loud 150 -1)) 0)))

;two of the scene's own, asleep, one half in the other
(defq vt_set (Tumble *vt_shapes*))
(vt-world vt_set :t vt_floor)
(defq vt_pair (map (# (. vt_set :put 0 (vt-at 64 %0 64) :nil :nil :t)) '(500 504)))
(each (# (. vt_set :rest %0)) vt_pair)
(assert-true "where one is is not clear while the other is in it" (not (. vt_set :clear? (first vt_pair))))
(. vt_set :hold (first vt_pair) :t)
(assert-true "what sleeps on one that is taken up wakes" (not (. vt_set :resting? (second vt_pair))))
(. vt_set :hold (second vt_pair) :t)
(assert-true "and once both are held each is clear" (every (# (. vt_set :clear? %0)) vt_pair))

;a world that goes round, a ball of stone in the middle of it: a thing by its one side is seen
;by an eye at the other, and one on its way is seen to go on, not to come round
(defq vt_wide (vt-at 256 256 256) vt_side (doubles (const (n2d 124)) +double_0 +double_0) scenery (. vt_things :scenery vt_wide))
(. scenery :put (. scenery :shape (first vt_dome)) (doubles +double_0 +double_0 +double_0))
(. vt_things :world scenery :t)
(defun vt-thrown (up)
	; (vt-thrown up) -> tumble
	;a ball from by the one side, so high, that falls along x
	(. vt_things :fire 0 (nums-add (nums-scale vt_side +double_-1) (vt-at 0 up 0)) (vt-at 100 0 0) (doubles +double_1 +double_0 +double_0)))
(vt-thrown 0)
(times 240 (. vt_things :step +vt_dt))
(assert-true "it falls round to the stone that is in its way, and rests on that" (and (. vt_things :resting? (first (get :things vt_things)))
	(< (abs (- (first (elem-get (first (get :things vt_things)) +tumbled_at)) (const (n2d (- 256 14 3))))) +double_1/2)))
(. vt_things :world scenery :t)
(vt-thrown 64)
(defun vt-seen ()
	; (vt-seen) -> num
	;where along x the one there is is seen
	(n2i (vt-sent vt_things +nest_in_moves +nest_thing_x)))
(assert-eq "what is just over the side is seen there" 132 (progn (. vt_things :send vt_side) (vt-seen)))
(defq vt_far (list))
(times 8 (times 10 (. vt_things :step +vt_dt)) (. vt_things :send vt_side) (push vt_far (vt-seen)))
(assert-true "and seen to go on as it falls away, further than round the world" (and (every (const <) (slice vt_far 0 -2) (rest vt_far)) (> (last vt_far) 388)))
(times 80 (times 10 (. vt_things :step +vt_dt)) (. vt_things :send vt_side))
(assert-eq "till the air has it" 0 (. vt_things :count))
(defq vt_odd (Tumble (list (list (nest-shape (nest-part +nest_kind_ball +vox_mat_brass '(1 0 0) '(1 0 0))) :thing))))
(vt-world vt_odd :t vt_floor)
(assert-error "a loose thing is about its middle, as that is what is met" (. vt_odd :put 0 vt_eye) "not about its middle")
