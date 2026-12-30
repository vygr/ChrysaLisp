;assures apps/demos/voxel/tumble
(report-header "Voxel's things that fall: the world as boxes, and what comes to rest on it")
(import "apps/demos/voxel/tumble.inc")

(defq +vt_dt (recip (n2d 60)) vt_world (vox-world) +vt_drop 40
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
			(nest-part +nest_kind_ball +vox_mat_walnut '(1.5 0 0) '(0 6 0) +nest_join_melt 0.5)) :thing)))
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
(defun vt-full (cx cy cz)
	; (vt-full num num num)
	;a cell of the world full of brass, and all of it solid
	(defq at (* 2 +int_size (vox-cell-index cx cy cz)))
	(buf-set (elem-get vt_world +vox_part_tree) at +type_uint (+ +vox_mat_brass (<< 1 +vox_blocks_at)))
	(defq solids (elem-get vt_world +vox_part_solids) along (/ +vox_cell +vox_solid) x (* cx along))
	(times (* along along)
		(defq at (* +int_size (+ (/ x +vox_int_bits) (* +vox_solid_wide (+ (* cy along) (% (!) along) (* +vox_solids (+ (* cz along) (/ (!) along))))))))
		(buf-set solids at +type_uint (logior (buf-get solids at +type_uint) (<< (dec (<< 1 along)) (% x +vox_int_bits))))))
(assert-list-eq "a chunk with nothing in it has no boxes" '() (chunk-solids vt_world '(0 0 0)))
(each (# (apply (const vt-full) %0)) '((0 0 0) (1 0 0) (0 1 0) (0 0 1) (1 0 1) (3 3 3)))
(defq vt_boxes (chunk-solids vt_world '(0 0 0)))
(assert-eq "a slab, a cell on it and one apart are three boxes" 3 (length vt_boxes))
(assert-eq "that have what is solid in them and nothing else" 0
	(reduce (lambda (wrong i)
			(defq at (map (# (+ 1 (* 4 (% (/ i %0) 8)))) '(1 8 64)) p (map (const n2d) at)
				in_box (some (lambda ((middle half)) (every (# (< (abs (- %0 %1)) %2)) p middle half)) vt_boxes))
			(if (nql (if in_box :t) (if (apply (const vox-block?) (cat (list vt_world) at)) :t)) (inc wrong) wrong))
		(map (lambda (_) (!)) (str-alloc 512)) 0))

;a floor of four chunks each way, one deep, as so thin a one as a cell can be
;pressed through by a heap, and things let go over the middle of it
(times 4 (defq vt_deep (!)) (times 256 (vt-full (% (!) 16) vt_deep (/ (!) 16))))
(defq vt_things (Tumble *vt_shapes*) vt_eye (vt-at 64 124 64) vt_down (doubles +double_0 +double_-1 +double_0)
	vt_right (doubles +double_1 +double_0 +double_0) vt_up (doubles +double_0 +double_0 +double_1))
(assert-list-eq "in no world none are thrown" '(0 1) (progn (. vt_things :fire 0 vt_eye vt_down)
	(list (. vt_things :count) (n2i (buf-get (first (second (. vt_things :reads))) 0 +type_float)))))
(. vt_things :world vt_world '(:nil :nil :nil) :t)
(vt-drop vt_things vt_eye vt_down vt_right vt_up)
(assert-eq "all of them in the open are" +vt_drop (. vt_things :count))
(times 240 (. vt_things :step +vt_dt))
(times 480 (. vt_things :step +vt_dt))
;what is not a ball, that may roll off it, nor has slid off an edge of it. Some
;are pressed into it by those on them, it is 32 deep, but none far
(defq vt_boxes (filter (# (and (= (elem-get %0 +tumbled_round) +double_0) (every (lambda (k) (< +double_0 (elem-get (elem-get %0 +tumbled_at) k) (const (n2d 128)))) '(0 2)))) (get :things vt_things))
	vt_high (map (# (second (elem-get %0 +tumbled_at))) vt_boxes))
(assert-true "all that does not roll comes to rest on it, none through it nor in the air" (every (# (< (const (n2d 24)) %0 (const (n2d 64)))) vt_high))
(assert-true "most of those sleep" (> (* 2 (length (filter (# (. vt_things :resting? %0)) vt_boxes))) (length vt_boxes)))
(defq vt_gen (second (second (. vt_things :reads))) vt_buf (first (second (. vt_things :reads))))
(. vt_things :send vt_eye)
(assert-true "they are sent anew each time, by turns" (and (= (second (second (. vt_things :reads))) (inc vt_gen)) (nql vt_buf (first (second (. vt_things :reads))))))
(assert-eq "a nest of all there are" (dec (* 2 (. vt_things :count))) (n2i (buf-get (first (second (. vt_things :reads))) 0 +type_float)))
(times 12 (vt-drop vt_things vt_eye vt_down vt_right vt_up))
(assert-true "never more than so many" (<= (. vt_things :count) +thrown_most))

;one that goes round has each the nearest to the eye it is, and in space nothing falls
(. vt_things :world vt_world '(:t :t :t) :nil)
(assert-eq "another world, and the last one's are gone" 0 (. vt_things :count))
(vt-drop vt_things (vt-at 5 200 1000) (doubles +double_0 +double_0 +double_1) vt_right (doubles +double_0 +double_1 +double_0))
(. vt_things :step +vt_dt)
(defq vt_near (vt-at 5 200 1000))
(. vt_things :send vt_near)
(bind '(vt_rows vt_at) (map (# (n2i (buf-get (first (second (. vt_things :reads))) (* %0 +int_size) +type_float))) (list +nest_head_rows +nest_head_things)))
(assert-true "all are about the eye, though it is at a face of the cube" (every (lambda (i)
		(every (lambda (e k) (< (abs (- e (n2d (buf-get (first (second (. vt_things :reads))) (* (+ vt_at (* i +nest_thing_size) k) +int_size) +type_float)))) (const (n2d 80)))) vt_near '(0 1 2)))
	(map (lambda (_) (!)) (. vt_things :places))))
(defq vt_first (lambda (k) (n2d (buf-get (first (second (. vt_things :reads))) (* (+ vt_at k) +int_size) +type_float))))
(. vt_things :send vt_near :t)
(assert-true "cut out of its world, all are where they are in the cube" (every (lambda (at) (every (# (<= +double_0 %0 +tumble_side)) at))
	(map (lambda (_) (map vt_first (list (* (!) +nest_thing_size) (+ (* (!) +nest_thing_size) 1) (+ (* (!) +nest_thing_size) 2)))) (. vt_things :places))))
(defq vt_was (map (const second) (. vt_things :places)))
(times 60 (. vt_things :step +vt_dt))
(assert-true "and nothing falls" (< (abs (- (reduce (const +) (map (const second) (. vt_things :places))) (reduce (const +) vt_was))) (const (n2d (* 40 20)))))

;a world that ends: over it is the open, though round the cube from there is not
(. vt_things :world vt_world '(:t :nil :t) :t)
(vt-drop vt_things (vt-at 32 1032 -12) (doubles +double_0 +double_0 +double_1) vt_right (doubles +double_0 +double_1 +double_0))
(assert-eq "over a world that ends, all are let go" +vt_drop (. vt_things :count))

(. vt_things :show 0 (vt-at 100 1000 100))
(. vt_things :step +vt_dt)
(assert-eq "one that is only seen is there with them" (inc +vt_drop) (. vt_things :count))

;one with nothing to land on falls no faster than it can, and is let go of
;once it has been round and round
(. vt_things :world vt_world '(:t :t :t) :t)
(. vt_things :fire 0 (vt-at 512 512 512) (nums-scale vt_down (const (n2d 300))))
(times 120 (. vt_things :step +vt_dt))
(assert-true "it falls, but not ever faster" (<= (const (n2d 300)) (vec-length (. vt_things :vel (first (get :things vt_things)))) (const (+ +tumble_top +double_1))))
(times 240 (. vt_things :step +vt_dt))
(assert-eq "falling for ever it is let go of" 0 (. vt_things :count))

;one that was put too far off to be seen is let go of, however slowly it goes
(. vt_things :fire 0 (vt-at 512 512 512) vt_right)
(elem-set (first (get :things vt_things)) +tumbled_fell (inc +tumble_fell))
(. vt_things :step +vt_dt)
(assert-eq "one marked to go is gone the next step" 0 (. vt_things :count))

;what a thing is on its way to is made as it comes to it, and the once
(. vt_things :world vt_world '(:nil :nil :nil) :t)
(defq vt_fall (nums-scale vt_down (const (n2d 100))))
(defun vt-made (y)
	; (vt-made num) -> (:t | :nil num)
	;is the chunk under a place made by one that falls there, and how many are
	(. vt_things :about (vt-at 48 y 48) vt_fall (vt-at 8 8 8) +vt_dt)
	(list (if (. (get :made vt_things) :find (chunk-key 1 1 1)) :t) (length (get :chunks vt_things))))
(assert-list-eq "a chunk a thing will come to can wait, but not when it is next to it, and is made the once" '((:nil 1) (:t 2) (:t 2))
	(map (const vt-made) '(80 66 65)))

;nor for one as big as it is far from it
(. vt_things :world vt_world '(:nil :nil :nil) :t)
(assert-list-eq "and sooner for a big one" '(:nil :t) (map (lambda (big)
		(. vt_things :about (vt-at 48 80 48) vt_fall (vt-at 8 big 8) +vt_dt)
		(if (. (get :made vt_things) :find (chunk-key 1 1 1)) :t)) '(8 24)))
(vt-made 65)

;held still no time goes by, so what is on its way does not come to rest in the air
(. vt_things :fire 0 (vt-at 64 512 64) vt_right)
(times (* 2 +tumble_quiet) (. vt_things :step +double_0))
(assert-true "held in the air, it is on its way still" (notany (# (. vt_things :resting? %0)) (get :things vt_things)))
(assert-list-eq "and goes on when let" '(:t) (map (# (< (second (elem-get %0 +tumbled_at)) (const (n2d 512)))) (progn (times 10 (. vt_things :step +vt_dt)) (get :things vt_things))))

;one on its way, looked at from outside and then not, is where it was seen
(. vt_things :world vt_world '(:t :t :t) :t)
(. vt_things :fire 0 (vt-at 700 512 512) vt_right)
(each (lambda ((x cut)) (. vt_things :step +vt_dt) (. vt_things :send (vt-at x 512 512) cut)) '((512 :nil) (1800 :t) (512 :nil)))
(. vt_things :step +vt_dt)
(assert-eq "it is not lost for having been looked at from outside" 1 (. vt_things :count))
(. vt_things :world vt_world '(:nil :nil :nil) :t)
(map (const vt-made) '(80 65))

;those that none is near are let go of, the oldest first, but for a few
(each (lambda (_) (defq c (list (% (!) 16) 20 (/ (!) 16))) (. vt_things :chunk c (apply (const chunk-key) c))) (str-alloc 200))
;and one more, that of the place it is
(defq vt_chunks (inc (length (get :chunks vt_things))))
(. vt_things :about (vt-at 80 80 48) vt_fall (vt-at 8 8 8) +vt_dt)
(assert-eq "too many chunks, and the oldest of them go" (- vt_chunks +chunk_go) (length (get :chunks vt_things)))
(assert-eq "to be made again if they are wanted" (- vt_chunks +chunk_go)
	(length (. (get :made vt_things) :tolist)))
