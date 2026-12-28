(report-header "Robots: a course made of its name and its grade, and the boxes its pieces are made of")

(import "apps/demos/robots/runner.inc")
(import "apps/demos/robots/race.inc")
(import "lib/mesh/check.inc")

;as good as nothing
(defq +rb_trace (n2d 0.0001))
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
		(some! (lambda () (defq at (course-at plan (* step (n2d (!)))) ok (<= (vec-dist at was) (* step (const (n2d 1.21))))) (setq was at) ok) '() :t 0 (inc many))) rb_all))
(assert-true "a piece is come onto where the last one is left, and as high"
	(every (lambda (plan)
		(every (lambda (piece)
			(defq m (piece-model piece) start (doubles (elem-get m 3) (elem-get m 7) (elem-get m 11)))
			(< (vec-dist start (course-at plan (- (* (n2d (!)) +piece_long) (const (n2d 0.0005))))) +rb_near)) plan)) rb_all))
(assert-true "a piece's instance, for the GPU, has it where its model does"
	(every (lambda (plan)
		(every (lambda (piece)
			(defq row (piece-row piece (doubles)) turn (cat (slice row 7 8) (slice row 4 7)) at (doubles +double_1 +double_2 +double_3))
			(< (vec-dist (slice (mat4x4-vec4-mul (piece-model piece) (cat at (doubles +double_1))) 0 3) (nums-add (slice row 0 3) (quat-vec3-rot turn at))) +rb_near)) plan)) rb_all))
(assert-true "every level is one there is, and only a climb goes to another, one up or down"
	(every (lambda (plan)
		(every (lambda (piece)
			(enum-bind +piece piece kind seed hard held state east north way level rise)
			(and (<= 0 level (dec +levels)) (<= 0 (+ level rise) (dec +levels)) (= (abs rise) (if (= kind +kind_climb) 1 0)))) plan)) rb_all))
(assert-list-eq "there are climbs up and climbs down" '(-1 0 1)
	(unique (sort (map (const last) (apply (const cat) rb_all)) (const -))))
(assert-eq "every kind there is but those of a battle ground comes in one of them" +kind_base
	(length (unique (sort (map (const first) (apply (const cat) rb_all)) (const -)))))

;what every piece has to keep to, for any to follow any
(defq rb_pieces (apply (const cat) rb_all) rb_near +rb_near)
(assert-true "every box of a piece has a size, and is within it, end to end and side to side"
	(every (lambda (piece)
		(defq verts (boxes-verts (piece-boxes piece)))
		(bind '(lo hi) (vec-bounds-box verts +corner_size))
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

;what is under what: no floor, step or beam has a lip to it, that a foot off its
;side would be caught under. A bridge and a gate are far enough up to walk under
(defun rb-within (a b axis)
	; (rb-within a b axis) -> :t | :nil
	;is one box no further than another either way
	(<= (+ (abs (- (elem-get (first a) axis) (elem-get (first b) axis))) (elem-get (second a) axis)) (+ (elem-get (second b) axis) rb_near)))
(assert-true "nothing has a lip for a foot to be caught under"
	(every (lambda (piece)
		(defq boxes (piece-boxes piece) down (neg (+ +ground_down (* +level_high (n2d (elem-get piece +piece_level))))) foot_of (lambda ((at half &ignore)) (- (second at) (second half))))
		(every (lambda (box)
			(defq foot (foot_of box))
			(or (/= (third box) +double_0) (<= foot (+ down rb_near)) (> foot (const (n2d 0.7)))
				(some (lambda (under)
					(and (< (foot_of under) (- foot rb_near)) (>= (+ (second (first under)) (second (second under))) (- foot rb_near)) (rb-within box under 0) (rb-within box under 2))) boxes))) boxes)) rb_pieces))

;every one of the crew has a way by a bridge: under it, with room over its head,
;or up a ramp, no steeper than any other is
(defun rb-lone (kind hard seed)
	; (rb-lone kind hard seed) -> (piece ...)
	;a piece between flats, all on level 0, straight on
	(map (# (list %0 seed (n2d hard) 0 0 0 (!) +way_north 0 0)) (list +kind_flat kind +kind_flat +kind_flat)))
(defq rb_bridges (map (# (second (rb-lone +kind_tunnel %0 2))) '(0 0.5 1)))
(assert-true "a bridge has a ramp each side, as wide as the widest of them" (every (lambda (piece)
		(defq ramps (filter (# (/= (third %0) +double_0)) (piece-boxes piece)))
		(and (= (length ramps) 4) (every (# (and (< (abs (third %0)) (const (n2d 0.45))) (> (first (second %0)) +double_1))) ramps))) rb_bridges))
(assert-list-eq "the low go under the highest, the tall over" '(:nil :t :nil :t) (map (# (mind-over? (mind-make %0 (rb-lone +kind_tunnel 0 2)) +double_10)) (list +crew_crab +crew_stilts +crew_worker +crew_brawler)))
(assert-list-eq "and over no other piece" '(:nil :nil) (map (# (mind-over? (mind-make +crew_brawler (rb-lone %0 1 2)) +double_10)) (list +kind_flat +kind_rubble)))
(defun rb-by (kind piece)
	; (rb-by kind piece) -> (by side high)
	;does one get by a piece with no help, how far to a side it went and how high
	(defq runner (. (Runner (rb-lone piece 0.3 2) kind) :put +double_4) side +double_0 high +double_0 k 0)
	(while (and (< (++ k) 900) (= (get :helped runner) 0) (< (get :far runner) (const (n2d 16.3))))
		(. runner :step (const (/ +double_1 (n2d 60))))
		(bind '(x y &ignore) (. runner :place))
		(if (< +piece_long (get :far runner) (* +double_2 +piece_long)) (setq side (max side (abs x)) high (max high y))))
	(list (and (= (get :helped runner) 0) (>= (get :far runner) (const (n2d 16.3)))) side high))
(bind '((rb_low rb_low_side rb_low_high) (rb_tall rb_tall_side rb_tall_high) (rb_round rb_round_side &ignore)) (map (lambda ((kind piece)) (rb-by kind piece)) (list (list +crew_crab +kind_tunnel) (list +crew_bruiser +kind_tunnel) (list +crew_worker +kind_rubble))))
(assert-true "a low one goes under the bridge" (and rb_low (< rb_low_side +double_1) (< rb_low_high +double_1)))
(assert-true "a tall one up a ramp, over it and down again" (and rb_tall (> rb_tall_side +lane_over) (> rb_tall_high (const (n2d 1.7)))))
(assert-true "and one goes round by the clear way through rubble" (and rb_round (> rb_round_side +double_1/2)))

;one on two feet can not go up by its body, as one on four may: it can lift a foot over
;the highest step there is
(defun rb-lift (kind)
	; (rb-lift kind) -> metres
	;as ./robot_drive.shader lifts it, all its act may add and as far as a leg folds
	(defq plan (crew-plan kind) at (# (elem-get plan %0)))
	(min (+ (at +plan_step_high) (* (n2d +act_most) (at +plan_foot_up))) (- (at +plan_stand_high) (at +plan_leg_near))))
(defq rb_lift_least (rb-lift +crew_brawler))
(defun rb-rises (kind)
	; (rb-rises kind) -> metres
	;the highest step up there is in a piece as hard as they come
	(defq tops (sort (unique (sort (cat (list +double_0) (map (lambda ((at half &ignore)) (+ (second at) (second half)))
		(filter (lambda ((& & pitch skin)) (and (= pitch +double_0) (/= skin +skin_earth))) (piece-boxes (second (rb-lone kind 1 2)))))) (const -))) (const -)))
	(reduce (const max) (map (const -) (rest tops) (most tops)) +double_0))
(assert-true (cat "it may clear the highest hurdle and stair, " (str rb_lift_least)) (every (# (> (- rb_lift_least (const (n2d 0.02))) (rb-rises %0))) (list +kind_hurdles +kind_stairs)))

;rubble: small, then big, then small, and its clear way is as wide as it is to be,
;and no straight line
(defq rb_rubble (second (rb-lone +kind_rubble 0.5 2)) rb_stones (filter (# (= (last %0) +skin_stone)) (piece-boxes rb_rubble))
	rb_tops (map (lambda (row) (reduce (lambda (top (at half &ignore)) (max top (+ (second at) (second half)))) (filter (lambda ((at &ignore)) (= (n2i (* (third at) (const (n2d 1.1)))) row)) rb_stones) +double_0)) '(1 4 7)))
(assert-true "rubble is highest in the middle of it" (and (< (* +double_2 (first rb_tops)) (second rb_tops)) (> (second rb_tops) (* +double_2 (last rb_tops)))))
(defun rb-clear? (x z)
	; (rb-clear? x z) -> :t | :nil
	(notany (lambda ((at half &ignore)) (and (< (abs (- x (first at))) (first half)) (< (abs (- z (third at))) (third half)))) rb_stones))
(assert-true "there is a clear way through it, by the middle of the course" (every (lambda (i)
		(defq at (course-at (rb-lone +kind_rubble 0.5 2) (+ +piece_long (/ (n2d i) +double_10))) z (- (third at) +piece_half))
		(every (# (rb-clear? (+ (first at) (n2d %0)) z)) '(-0.6 0 0.6))) (map! (const !) '() 0 80)))
(assert-true "and no straight one" (every (lambda (x) (some (lambda (z) (some (# (not (rb-clear? (/ (n2d (+ x %0)) +double_10) (/ (n2d z) +double_10)))) '(-4 -2 0 2 4))) (map! (const !) '() 0 80))) (map! (# (- (!) 35)) '() 0 71)))

;the faces of a box, turned or not: each triangle goes round the way its
;normal is, and that is out of the box
(defq rb_box (list (doubles +double_1 +double_2 +double_3) (doubles +double_1/2 +double_1 +double_2) (const (n2d 0.4)) +skin_steel)
	rb_verts (boxes-verts (list rb_box)) rb_tri (* 3 +corner_size))
(assert-eq "a box is twelve triangles" (* 12 rb_tri) (length rb_verts))
(assert-true "each wound as its way out, of length 1, out of the box"
	(some! (lambda ()
		(defq at (* (!) rb_tri) p (# (slice rb_verts (+ at (* %0 +corner_size)) (+ at (* %0 +corner_size) 3))) a (p 0) n (slice rb_verts (+ at 3) (+ at 6))
			around (vec-cross-3d (nums-sub (p 1) a) (nums-sub (p 2) a)))
		(and (> (vec-dot around n) +double_0) (< (abs (- (vec-length n) +double_1)) rb_near) (> (vec-dot (nums-sub a (first rb_box)) n) +double_0)))
		'() :t 0 12))
(assert-true "a slope goes up as it goes along"
	(progn
		(defq boxes (piece-boxes (list +kind_ramp 1 +double_1 0 0 0 0 0 0 0)))
		(> (third (third boxes)) +double_0 (third (last boxes)))))

;what a robot stands on is what is drawn: the corners of each solid of a
;course are corners of its pieces' boxes, where they are drawn
(assert-true "the solids of a course are where its pieces are drawn"
	(every (lambda (plan)
		(defq bounds (lambda (verts stride) (vec-bounds-box verts stride))
			drawn (apply (const cat) (map (lambda (piece)
				(defq model (piece-model piece))
				(map (lambda (box)
					(defq out (doubles) verts (boxes-verts (list box)))
					(each! (lambda () (defq v (mat4x4-vec4-mul model (cat (slice verts (* (!) +corner_size) (+ (* (!) +corner_size) 3)) (const (doubles +double_1)))))
						(push out (first v) (second v) (third v))) '() 0 (/ (length verts) +corner_size))
					(vec-bounds-box out 3)) (piece-boxes piece))) plan)))
		(every (lambda ((at half turn) (lo hi))
			(defq reach (reduce! (lambda (out axis along) (nums-add-scaled out (nums-abs axis) along)) (list (quat-axes turn) half) (doubles +double_0 +double_0 +double_0)))
			(and (< (vec-dist lo (nums-sub at reach)) rb_near) (< (vec-dist hi (nums-add at reach)) rb_near))) (course-solids plan) drawn))
		(list (course-plan "elm" 0) (course-plan "ash" 4))))

;what lights a course: two under each gate, posts by turns at either side, one
;at every corner, each by its square and out of the way of the course, its foot on
;the ground and its lamp in over the floor
(defq rb_plan (course-plan "elm" 3) rb_lamps (course-lamps rb_plan) rb_posts (filter (const second) rb_lamps) rb_mid (lambda (at) (list (n2i (floor (+ (/ (first at) +piece_long) +double_1/2))) (n2i (floor (+ (/ (third at) +piece_long) +double_1/2)))))
	rb_squares (map (# (slice %0 +piece_east +piece_way)) rb_plan))
(assert-eq "two lamps under each gate" 4 (- (length rb_lamps) (length rb_posts)))
(assert-true "a post for every few squares" (<= (/ (length rb_plan) 3) (length rb_posts) (length rb_plan)))
(assert-true "every corner is lit" (every (lambda (piece square)
		(or (/= (first piece) +kind_corner) (some (lambda (((at &ignore) &ignore)) (every (const =) square (rb_mid at))) rb_posts))) rb_plan rb_squares))
(assert-list-eq "the lamps are over the course, and no post is in its way" '(:t :t) (list
	(every (lambda (((at &ignore) &ignore)) (some (# (every (const =) %0 (rb_mid at))) rb_squares)) rb_lamps)
	(every (lambda ((& (foot &ignore))) (notany (# (every (const =) %0 (rb_mid foot))) rb_squares)) rb_posts)))
(assert-true "a post is from the ground up to its lamp" (every (lambda (((at &ignore) (foot high &ignore)))
		(and (< (abs (+ (second foot) +ground_down)) rb_near) (< +double_0 (- (+ (second foot) high) (second at)) +double_1/2))) rb_posts))
(assert-true "the ground under every square of it is lit, each once" (progn
	(defq rb_ground (course-around rb_plan))
	(and (every (lambda (square) (some (# (every (const =) square (rb_mid (list (first %0) +double_0 (second %0))))) rb_ground)) rb_squares)
		(= (length rb_ground) (length (unique (sort (map (const str) rb_ground))))))))

;the robot: it stands, walks on along a course, and is up again when shoved
(defq rb_run (. (Runner (course-plan "elm" 0) +crew_worker) :put +double_1) rb_dt (const (/ +double_1 (n2d 60))) +rb_apart (n2d 0.4))
(defun rb-upright () (second (second (quat-axes (. (get :world rb_run) :turn 0)))))
(. rb_run :tell +told_stand)
(times 60 (. rb_run :step rb_dt))
(assert-true "told to stand it stands" (and (> (rb-upright) (const (n2d 0.98))) (< (abs (- (get :far rb_run) +double_1)) +double_1/4)))
(. rb_run :shove (doubles (const (n2d 25)) +double_0 +double_0))
(times 60 (. rb_run :step rb_dt))
(assert-true "shoved, it keeps its feet" (> (rb-upright) (const (n2d 0.98))))
(. rb_run :tell +told_walk)
(times 180 (. rb_run :step rb_dt))
(assert-true "told to walk it goes on along the course, on its feet" (and (> (get :far rb_run) +double_3) (> (rb-upright) (const (n2d 0.9)))))
;the one on wheels was thrown a third of a metre up as it was let go, all its
;net asked for done at once
(defq rb_off (. (. (Runner (course-plan "elm" 0) +crew_buggy) :put +double_1) :tell +told_stand) rb_top +double_-10)
(times 60 (. rb_off :step rb_dt))
(defq rb_low (second (. rb_off :place)))
(. rb_off :tell +told_walk)
(times 60 (. rb_off :step rb_dt) (setq rb_top (max rb_top (second (. rb_off :place)))))
(assert-true "let go it sets off, and does not leap" (< (- rb_top rb_low) (const (n2d 0.12))))
(. rb_run :tell +told_limp)
(times 90 (. rb_run :step rb_dt))
(assert-true "limp, it is down on its body, and that is no fall"
	(and (< (- (second (. rb_run :place)) (second (course-at (get :course rb_run) (get :far rb_run)))) +rb_apart) (= (get :falls rb_run) 0)))

;on a flat floor its trot, that no network has a hand in, is about a metre a
;second, more at one moment and less at another, each foot flat as it is down,
;and no ankle comes open
(defq rb_flat (. (Jointed) :solids (list (list (doubles +double_0 +double_-1 +double_0) (doubles +double_10 +double_1 +double_10) :nil)))
	rb_bot (robot-make rb_flat +crew_worker (doubles +double_0 +double_0 +double_0) (quat-unity)) rb_mind (mind-make +crew_worker) rb_tilt +double_1 rb_open +double_0)
(defun rb-stride (frames)
	(times frames (mind-on rb_mind rb_flat rb_bot rb_dt +double_1 +double_1) (. rb_flat :step rb_dt)
		(each (# (if (< (second (. rb_flat :place %0)) (const (n2d 0.021))) (setq rb_tilt (min rb_tilt (second (second (quat-axes (. rb_flat :turn %0)))))))) (elem-get rb_bot +robot_feet))
		(each (# (setq rb_open (max rb_open (. rb_flat :open %0)))) (elem-get rb_bot +robot_ankles))))
(rb-stride 90)
(defq rb_from_z (third (. rb_flat :place 0)))
(rb-stride 240)
(assert-true "it goes as fast as its stride says" (< (const (n2d 0.7)) (/ (- (third (. rb_flat :place 0)) rb_from_z) +double_4) (const (n2d 1.6))))
(assert-true "a foot that is down is flat" (> rb_tilt (const (n2d 0.95))))
(assert-true "and no ankle comes open by more than a hair" (< rb_open (const (n2d 0.008))))

;it feels what it weighs, by its feet, and two of them do not go through each
;other: one let fall on another lies on it
(defun rb-standing (n)
	; (rb-standing n) -> (world robots)
	;so many, one over the other, stood for a second on a flat floor
	(defq world (. (Jointed) :solids (list (list (doubles +double_0 +double_-1 +double_0) (doubles +double_10 +double_1 +double_10) :nil)))
		robots (map! (# (robot-make world +crew_worker (doubles +double_0 (* (n2d (!)) (const (n2d 1.1))) +double_0) (quat-unity))) '() 0 n) mind (mind-make +crew_worker))
	(times 90 (each (# (mind-on mind world %0 rb_dt +double_0 +double_1)) robots) (. world :step rb_dt))
	(list world robots))
(bind '(rb_one (rb_bot)) (rb-standing 1))
(assert-true "its four feet are pressed by all it weighs, 20.6 kg" (< (const (n2d 190)) (reduce (const +) (map (# (. rb_one :press %0)) (elem-get rb_bot +robot_feet))) (const (n2d 215))))
(bind '(rb_two (rb_under rb_over)) (rb-standing 2))
(assert-true "one let fall on another is held up by it" (> (- (second (. rb_two :place (first rb_over))) (second (. rb_two :place (first rb_under)))) +double_1/5))

;each of the crew, on a flat floor with no network, stands, and then trots, or
;rolls, on the way it looks, upright, all its legs on it
(defun rb-goes (kind)
	; (rb-goes kind) -> (metres_a_second least_up most_open)
	(defq world (. (Jointed) :solids (list (list (doubles +double_0 +double_-1 +double_0) (doubles +double_10 +double_1 +double_10) :nil)))
		robot (robot-make world kind (doubles +double_0 +double_0 +double_0) (quat-unity)) mind (mind-make kind (rb-lone +kind_flat 0 0)) up +double_1 open +double_0)
	(mind-put mind +double_0)
	(times 60 (mind-on mind world robot rb_dt +double_0 +double_1) (. world :step rb_dt))
	(defq from (third (. world :place 0)))
	(times 180 (mind-on mind world robot rb_dt +double_1 +double_1) (. world :step rb_dt)
		(setq up (min up (second (second (quat-axes (. world :turn 0))))))
		(each (# (setq open (max open (. world :open %0)))) (elem-get robot +robot_ankles)))
	(list (/ (- (third (. world :place 0)) from) +double_3) up open))
(defq rb_goings (map! (# (rb-goes (!))) '() 0 +crew_size))
(assert-true (cat "each of the crew goes on: " (str (map (const first) rb_goings))) (every (# (< (const (n2d 0.3)) (first %0) (const (n2d 2.5)))) rb_goings))
(assert-true "and stays up" (every (# (> (second %0) (const (n2d 0.9)))) rb_goings))
(assert-true "and in one piece" (every (# (< (third %0) (const (n2d 0.008)))) rb_goings))
;one on two feet is kept up by them, with no net, though it is shoved each way
(defun rb-shoved (kind)
	; (rb-shoved kind) -> double
	;the least upright it was
	(defq runner (Runner (map! (# (list +kind_flat 7 +double_0 0 0 0 (!) +way_north 1 0)) '() 0 8) kind) world (get :world runner) up +double_1)
	(def runner :mind (mind-make kind (get :course runner)))
	(. runner :put +double_2)
	(each (lambda (way)
			(. runner :shove (nums-scale (doubles-of way) (* (crew-weight kind) (const (n2d 0.35)))))
			(times 120 (. runner :step rb_dt)
				(setq up (min up (second (second (quat-axes (. world :turn 0))))))))
		'((0 0 0) (0 0 1) (1 0 0) (0 0 -1) (-1 0 0)))
	up)
(defq rb_shoved (rb-shoved +crew_brawler))
(assert-true (cat "two feet are enough, though it is shoved: " (str rb_shoved)) (> rb_shoved (const (n2d 0.85))))

;a squad: each knows of its mates, and one that comes on another meets it, and
;does not go through it
;halted from a trot, the heaviest, the tallest and the one on two feet
(assert-list-eq "none falls as it comes to a halt, and it is still soon" '(:nil :nil :nil) (map (lambda (kind)
	(defq runner (. (. (Runner (map! (# (list +kind_flat 7 +double_0 0 0 0 (!) +way_north 1 0)) '() 0 8) kind) :put +double_2) :tell +told_walk) dt (const (/ +double_1 (n2d 60))) down :nil)
	(times 210 (. runner :step dt))
	(. runner :tell +told_stand)
	(times 150 (. runner :step dt) (if (> (get :down runner) +double_0) (setq down :t)))
	(or down (> (vec-length (. (get :world runner) :vel 0)) +double_1))) (list +crew_bruiser +crew_stilts +crew_brawler)))

(defq rb_squad (. (Squad (course-plan "elm" 0) (list (list +crew_stilts) (list +crew_bruiser))) :tell +told_stand) rb_near (get :runners rb_squad))
(each (# (. %0 :put %1) (elem-set (get :mind %0) +mind_net :nil)) rb_near (list +double_1 +double_3))
(times 90 (. rb_squad :step rb_dt))
(assert-list-eq "each is the other's mate" '(1 0) (map (# (n2i (mind-keep (get :mind %0) +keep_mate))) rb_near))
(assert-true "it is solid to its mates once it is clear of them" (every (# (> (mind-keep (get :mind %0) +keep_solid) +double_1/2)) rb_near))
(defun rb-gap ()
	; (rb-gap) -> double
	(bind '(a b) (map (# (. %0 :place)) rb_near))
	(vec-dist a b))
(defq rb_stood (. (second rb_near) :place))
(. (first rb_near) :tell +told_walk)
(times 240 (. rb_squad :step rb_dt))
(assert-true "the light one hardly moves the heavy one" (< (vec-dist rb_stood (. (second rb_near) :place)) +double_1/10))
(assert-true (cat "one that walks into its mate is stopped by it, " (str (rb-gap)) " m off") (> (rb-gap) +rb_apart))

;one that comes on a slower one goes round it, by a lane that is not taken
(defq rb_pair (Squad (course-plan "elm" 0) (list (list +crew_crab) (list +crew_worker))) rb_two (get :runners rb_pair))
(each (# (. %0 :put %1 +double_0 (list))) rb_two (list +double_1 +double_5))
(def (second rb_two) :told +told_stand)
(. rb_pair :step rb_dt)
(defq rb_taken (map! (# (mind-keep (get :mind (first rb_two)) (+ +keep_taken (!)))) '() 0 +lanes_many))
(assert-true "the lane of the one ahead is taken, and those out by the sides are not" (and (> (elem-get rb_taken (/ +lanes_many 2)) +double_1/10) (= (first rb_taken) (last rb_taken) +double_0)))
(times 600 (if (< (get :far (first rb_two)) (+ (get :far (second rb_two)) +double_1)) (. rb_pair :step rb_dt)))
(assert-true "it goes round one that stands in its way, by itself" (and (> (get :far (first rb_two)) (+ (get :far (second rb_two)) +double_1)) (= (get :helped (first rb_two)) 0)))

;one is pointed at: the line to it finds it, that to the sky none
(each (# (assert-eq "the one that is pointed at" (!) (. rb_squad :under (doubles +double_0 +double_10 +double_10) (vec-norm (nums-sub (. %0 :place) (doubles +double_0 +double_10 +double_10))) +double_0))) rb_near)
(assert-eq "and none where there is none" :nil (. rb_squad :under (doubles +double_0 +double_10 +double_10) (doubles +double_0 +double_1 +double_0) +double_0))

;what each is seen as: each mesh closed, its bones those of the physics, and its
;pistons joining the two parts of each leg however it is bent
(import "lib/mesh/check.inc")
(defq rb_looks (map! (# (look-meshes (!))) '() 0 +crew_size))
;the skin that is seen from before a head, in a line with a place on it
(defun rb-seen (verts x y)
	(defq most +double_-10 skin :nil)
	(each (lambda (tri)
			(bind '(a b c) (map (# (slice tri (* %0 12) (+ (* %0 12) 3))) '(0 1 2)))
			(defq side (lambda (p q) (- (* (- (first q) (first p)) (- y (second p))) (* (- (second q) (second p)) (- x (first p))))) u (side b c) v (side c a) w (side a b) all (+ u v w))
			(when (and (/= all +double_0) (or (<= +double_0 (min u v w)) (>= +double_0 (max u v w))))
				(defq z (/ (+ (* u (third a)) (* v (third b)) (* w (third c))) all))
				(if (> z most) (setq most z skin (n2i (elem-get tri 6)))))) (partition verts 36))
	skin)
(assert-true "nothing is over the eye of any, that has one" (every (lambda (look)
	(defq verts (nums-convert (elem-get look +droid_head) (doubles)) glass (filter (# (= (n2i (elem-get %0 6)) +hide_eye)) (partition verts 12)))
	(or (empty? glass) (progn
		(defq most (reduce (const nums-max) (map (# (slice %0 0 3)) glass)) least (reduce (const nums-min) (map (# (slice %0 0 3)) glass)) mid (nums-scale (nums-add most least) +double_1/2) off (* (- (first most) (first mid)) (const (n2d 0.63))))
		(every (lambda ((x y)) (eql (rb-seen verts (+ (first mid) (* off (n2d x))) (+ (second mid) (* off (n2d y)))) +hide_eye)) '((0.1 0.2) (1.0 0.1) (-1.0 0.1) (0.1 1.0) (0.1 -1.0)))))) rb_looks))
(assert-list-eq "each mesh of each of the crew is closed" (map (const (lambda (&ignore) 0)) rb_looks)
	(map (lambda (meshes) (length (filter (# (notevery (const =) (mesh-edges (nums-convert %0 (doubles)) +corner_size) '(0 0))) meshes))) rb_looks))
;what it meets the world by lies along what is seen of it: nearly all of each
;mesh is in its shapes or hardly out of them, and no shape is far out of its mesh
(defun rb-fit (mesh shapes at)
	; (rb-fit mesh shapes at) -> (percent out)
	;how much of a mesh is within 3 cm of its shapes, and how far the furthest
	;of them goes past the box of the mesh; the mesh moved by at
	(defq near 0 many 0 verts (nums-convert mesh (doubles)) lo :nil hi :nil out +double_0)
	(each (# (defq place (nums-add at (slice %0 0 3))) (++ many)
			(setq lo (if lo (nums-min lo place) place) hi (if hi (nums-max hi place) place))
			(if (some (lambda ((mid half turn &ignore))
				(defq off (nums-sub place mid))
				(every (# (< %0 (const (n2d 0.03)))) (nums-sub (nums-abs (if turn (quat-vec3-rot (quat-conj turn) off) off)) half))) shapes) (++ near)))
		(partition verts +corner_size))
	(each (lambda ((mid half turn &ignore))
			(if turn (setq half (reduce (const nums-add) (map (lambda (axis size) (nums-abs (nums-scale axis size))) (quat-axes turn) half))))
			(setq out (reduce max (nums-sub (nums-add mid half) hi) (reduce max (nums-sub lo (nums-sub mid half)) out)))) shapes)
	(list (/ (* near 100) many) out))
(each (lambda (meshes)
		(defq kind (!) frame (elem-get +crew_frames kind) none (const (doubles +double_0 +double_0 +double_0)))
		(bind '(body upper lower foot) (crew-shapes frame))
		(defq fits (list (rb-fit (elem-get meshes +droid_body) body none) (rb-fit (elem-get meshes +droid_head) body (doubles-of (elem-get (elem-get +crew_looks kind) +look_neck)))
			(rb-fit (elem-get meshes +droid_upper) upper none) (rb-fit (elem-get meshes +droid_lower) lower none)
			(rb-fit (elem-get meshes +droid_foot) foot (doubles +double_0 (- (n2d (first (elem-get frame +frame_lengths))) (n2d (last (elem-get frame +frame_highs)))) +double_0))))
		(assert-true (cat "what is seen of the " (first frame) " is what is met, a mesh in each hundred: " (str (map (const first) fits)))
			;the upper part of a leg that swings by a wheel is met less than seen
			(every (# (or (> (first %0) 75) (and (= (!) +droid_upper) (find kind (list +crew_tracker +crew_launcher +crew_buggy +crew_half +crew_trike))))) fits)))
	rb_looks)

(defq rb_drawn (droid-instances (list (. rb_run :pose))) rb_pairs (droid-instances (list (. rb_run :pose) (. rb_run :pose))) rb_eight (# (/ (length (second %0)) 8)))
(assert-list-eq "a robot is a body, a head, a beacon, a gun on its house and four of all else" '(1 1 4 4 4 4 4 1 1 1) (map rb_eight rb_drawn))
(assert-list-eq "two robots are as many draws, of twice as many" '(2 2 8 8 8 8 8 2 2 2) (map rb_eight rb_pairs))
;the tracks of the tracker: both of all their links, those on the ground still
;as it goes over them, those on top going on ahead of it, each side by itself.
;By no network, as one that has learnt may push off hard enough to slip
(defq rb_tracked (. (Runner (course-plan "elm" 0) +crew_tracker) :put +double_1) rb_links (list) rb_ways (list))
(elem-set (get :mind rb_tracked) +mind_net :nil)
(defun rb-links () (partition (nums-convert (second (some (# (if (= (first %0) +droid_link) %0)) (droid-instances (list (. rb_tracked :pose))))) (doubles)) 8))
(times 60 (. rb_tracked :step rb_dt))
(times 12
	(defq was (rb-links) body (third (. rb_tracked :place)))
	(. rb_tracked :step rb_dt)
	(defq now (rb-links) on (- (third (. rb_tracked :place)) body) floor_at (reduce (# (min %0 (second %1))) now +double_10))
	(push rb_links (length now))
	(each (lambda (b)
			;the one it was is the one it is nearest to, as they go less than half
			;of a link in a step
			(defq a (first was) at (slice b 0 3) near +double_10)
			(each (# (if (< (defq far (vec-dist (slice %0 0 3) (nums-sub at (doubles +double_0 +double_0 on)))) near) (setq near far a %0))) was)
			(push rb_ways (list (cond ((< (- (second b) floor_at) (const (n2d 0.004))) :down) ((> (- (second b) floor_at) (const (n2d 0.21))) :top) (:side))
				(/ (- (third b) (third a)) on)))) now))
(defun rb-way (which) (map (const second) (filter (# (eql (first %0) which)) rb_ways)))
(assert-list-eq "two tracks of 26 links" '(:t 52) (list (every (# (= %0 52)) rb_links) (first rb_links)))
(assert-true (cat "those on the ground lie still, " (str (length (rb-way :down)))) (and (nempty? (rb-way :down)) (every (# (< (abs %0) (const (n2d 0.3)))) (rb-way :down))))
(assert-true (cat "those on top go ahead twice as fast as it does, " (str (length (rb-way :top)))) (and (nempty? (rb-way :top)) (every (# (< (const (n2d 1.5)) %0 (const (n2d 2.5)))) (rb-way :top))))
(assert-list-eq "in the order of its meshes" (list +droid_body +droid_head +droid_upper +droid_lower +droid_barrel +droid_rod +droid_foot +droid_beacon (arm-shape +weapon_light +mount_house) (arm-shape +weapon_light +mount_gun)) (map (const first) rb_pairs))
(defq rb_rig (. rb_run :pose))
(bind '((rb_head rb_head_way) (rb_beacon rb_beacon_way)) (droid-lights rb_rig))
(assert-true "it has a light ahead of its head, that looks ahead" (> (vec-dot rb_head_way (nums-sub rb_head (. rb_rig :place +bone_head))) (const (n2d 0.19))))
(assert-true "and a beacon over its body, that looks down a little" (and (> (second rb_beacon) (second (. rb_rig :place +bone_body))) (< (vec-dot rb_beacon_way (second (quat-axes (. (get :world rb_run) :turn 0)))) +double_0)))
;each of a squad's lights is an input of both the shaders, and they have no more
(defq rb_rays (map (const str) (reduce (const cat) (ray-names) (list))) rb_inputs (# (filter (# (and (starts-with "ray" %0) (<= (code "0") (code (last %0)) (code "9"))))
	(split (load (cat "apps/demos/robots/" %0)) (const (char-class " ()\t\n"))))))
(assert-eq "each of the crew has two lights" (* 3 +shine_size (length (const +squad_first))) (length rb_rays))
(each (lambda (file)
		(defq inputs (rb_inputs file))
		(assert-true (cat "all of them are lit by in " file) (every (# (find %0 inputs)) rb_rays))
		(assert-true (cat "and no more in " file) (every (# (find %0 rb_rays)) inputs)))
	'("droid_lit.shader" "robot_lit.shader"))
(times 30 (. rb_run :step rb_dt))
(assert-true "that goes round" (> (vec-dist rb_beacon_way (second (elem-get (droid-lights (. rb_run :pose)) +shine_beacon))) +double_1/2))
(defq rb_joined +double_0 rb_held +double_0 rb_long +double_10 rb_most +double_0
	rb_turned +double_0
	;the turn of an instance, that is x y z w for the shader, w x y z
	rb_turn (lambda (inst) (cat (slice inst 7 8) (slice inst 4 7)))
	;a place z along the mesh of an instance, where it is
	rb_from (lambda (inst z) (nums-add (slice inst 0 3) (quat-vec3-rot (rb_turn inst) (doubles +double_0 +double_0 (* z (elem-get inst 3)))))))
(. rb_run :tell +told_walk)
(times 60
	(. rb_run :step rb_dt)
	(defq rb_world (get :world rb_run) rb_robot (get :robot rb_run)
		rb_all (map (# (partition (nums-convert (second %0) (doubles)) 8)) (droid-instances (list (. rb_run :pose)))))
	(each (lambda (part inst) (setq rb_held (max rb_held (vec-dist (. rb_world :place part) (slice inst 0 3)))
			rb_turned (max rb_turned (vec-dist (. rb_world :turn part) (rb_turn inst)))))
		(elem-get rb_robot +robot_lowers) (elem-get rb_all +droid_lower))
	(each (lambda (barrel rod)
			;the rod's far end just in the barrel's mouth, 12 cm along it
			(setq rb_long (min rb_long (elem-get rod 3)) rb_most (max rb_most (elem-get rod 3)))
			(if (> (elem-get rod 3) (const (n2d 0.001)))
				(setq rb_joined (max rb_joined (vec-dist (rb_from rod +double_1) (rb_from barrel (const (n2d 0.12))))))))
		(elem-get rb_all +droid_barrel) (elem-get rb_all +droid_rod)))
(assert-true "each part is drawn where the physics has it" (< rb_held +rb_trace))
(assert-true "and turned as it has it" (< rb_turned +rb_trace))
(assert-true "each piston's rod goes from its pin into its barrel" (< rb_joined (const (n2d 0.001))))
(assert-true "and slides as it walks" (> (- rb_most rb_long) (const (n2d 0.005))))
;and with what is the same for all of it after each
(defq rb_tail (doubles +double_5 +double_6) rb_tailed (droid-instances (list (. rb_run :pose)) (list rb_tail)))
(assert-true "each instance is that and its robot's own after it"
	(every (lambda ((shape them) (as own)) (and (= shape as) (eql own (nums-convert (apply (const cat) (reduce (# (push %0 %1 rb_tail)) (partition (nums-convert them (doubles)) 8) (list))) (floats)))))
		(droid-instances (list (. rb_run :pose))) rb_tailed))
;its feet: stood on a floor, and on a slope, each cup is flat on it, its sole
;on it; held up off it they hang level; and none is over further than its ankle goes
(defun rb-feet (solids turn up)
	; (rb-feet solids turn up) -> ((way high) ...)
	;the way up of each cup of one put turned on solids, stood for a while,
	;or not stood but held so far up, and where its sole is
	(defq world (. (Jointed) :solids solids) robot (robot-make world +crew_worker (doubles +double_0 (ifn up +double_0) +double_0) turn) rig (droid-rig +crew_worker (crew-fitted +crew_worker)) mind (mind-make +crew_worker) out (list))
	(unless up (times 90 (mind-on mind world robot rb_dt +double_0 +double_1) (. world :step rb_dt)))
	(droid-pose rig world robot +double_0 +double_0 +double_0)
	(. rig :each (lambda (bone at turn)
		(when (and (>= bone +bone_leg) (= (% (- bone +bone_leg) +leg_size) +leg_foot))
			(defq way (second (quat-axes turn)))
			(push out (list way (nums-add-scaled at way (const (n2d -0.055))))))))
	out)
(defq rb_lean (quat-axis-angle (doubles +double_1 +double_0 +double_0) +double_1/5) rb_upward (doubles +double_0 +double_1 +double_0) rb_out (quat-vec3-rot rb_lean rb_upward)
	rb_flat? (lambda (way feet) (every (# (> (nums-dot (first %0) way) (const (n2d 0.9999)))) feet)))
(defq rb_feet (rb-feet (list (list (doubles +double_0 +double_-1 +double_0) (doubles +double_9 +double_1 +double_9) :nil)) (quat-unity) :nil))
(assert-list-eq "stood on a floor its four cups are flat, their soles on it" '(4 :t :t) (list (length rb_feet) (rb_flat? rb_upward rb_feet)
	(every (# (< (abs (second (second %0))) (const (n2d 0.012)))) rb_feet)))
(defq rb_feet (rb-feet (list (list (nums-scale rb_out +double_-1) (doubles +double_9 +double_1 +double_9) rb_lean)) rb_lean :nil))
(assert-list-eq "on a slope they lie as it does" '(:t :t) (list (rb_flat? rb_out rb_feet)
	(every (# (< (abs (nums-dot (second %0) rb_out)) (const (n2d 0.012)))) rb_feet)))
(assert-true "up in the air they hang level" (rb_flat? rb_upward (rb-feet (list) (quat-unity) +double_2)))
;its mind: with no network its act is nothing, what it keeps is as it was put,
;and what it senses is of the length its network has
(defq rb_course (course-plan "elm" 2) rb_mind (mind-put (mind-make +crew_worker rb_course) +double_3) rb_model (robot-model))
(assert-eq "it knows where it was put" 3 (n2i (mind-keep rb_mind +keep_far)))
(assert-list-eq "its network sees what it senses, and gives its act and a value" (list +sense_size (inc +act_size)) (list (nn-ins rb_model) (nn-outs rb_model)))
(defq rb_rows (nums-convert (first (pieces-rows rb_course 0 0)) (doubles)) rb_solids (second (pieces-rows rb_course 0 0)))
(assert-eq "a row for each piece" (* (length rb_course) +tell_size) (length rb_rows))
(assert-eq "its solids are in the order the world has them" (str (course-solids rb_course)) (str rb_solids))
(assert-eq "and all of them are some piece's" (length rb_solids)
	(reduce (# (+ %0 (n2i (elem-get %1 +tell_solids)))) (partition rb_rows +tell_size) 0))

;one with a wheel in its middle turns by the two at its sides, and that one goes
;as fast as the two do between them
(defq rb_drive (shader-load "apps/demos/robots/robot_drive.shader") rb_native (shader-vp-kernel rb_drive))
(defun rb-wheels (astray)
	; (rb-wheels astray) -> (doubles ...)
	;how fast each wheel of the trike is told to go, so far off its way
	(defq keeps (nums-convert (fill (cap +keep_size (doubles)) +keep_size +double_0) (floats)) aims (nums-convert (fill (cap (* +robot_joint_size +aim_row_size) (doubles)) (* +robot_joint_size +aim_row_size) +double_0) (floats))
		told (nums-convert (fill (cap (+ +act_size +rl_more_size) (doubles)) (+ +act_size +rl_more_size) +double_0) (floats)))
	(elem-set (elem-set keeps +keep_pace +float_1) +keep_astray (n2f astray))
	(shader-vp-run rb_drive rb_native (shader-vp-frame rb_drive rb_native (list (list 'go +double_1) (list 'dt rb_dt))) 0 1
		(list told keeps aims (nums-convert (crew-plan +crew_trike) (floats))))
	(map! (# (n2d (elem-get aims (+ (* (+ (* (!) +leg_joint_size) +leg_joint_ankle) +aim_row_size) +aim_row_a)))) '() 0 (crew-legs +crew_trike)))
(bind '(rb_behind rb_left rb_right rb_before) (rb-wheels +double_0))
(assert-true "straight on, its four wheels go alike" (and (> rb_behind +double_1) (= rb_behind rb_left rb_right rb_before)))
(bind '(rb_behind rb_left rb_right rb_before) (rb-wheels +double_1/5))
(assert-true "it turns by the two at its sides, those in its middle go between them"
	(and (= rb_behind rb_before) (> (abs (- rb_left rb_right)) +double_1) (< (abs (- (* +double_2 rb_behind) rb_left rb_right)) (const (n2d 0.002)))))

;asked for half its trot it goes about half as fast, to back one on wheels
;backs, and to hold and face another way it stays where it is and turns, by its
;trot alone; one on feet is to learn to back, and not to wander as it turns
(defun rb-heading (world)
	(defq ahead (third (quat-axes (. world :turn 0))))
	(atan2 (first ahead) (third ahead)))
(defun rb-asked (kind pace face)
	; (rb-asked kind pace face) -> (metres_a_second turned)
	(defq world (. (Jointed) :solids (list (list (doubles +double_0 +double_-1 +double_0) (doubles +double_10 +double_1 +double_10) :nil)))
		robot (robot-make world kind (doubles +double_0 +double_0 +double_0) (quat-unity)) mind (mind-ask (mind-make kind) pace face))
	(times 240 (elem-set (first mind) +keep_astray (n2f (if (= pace +double_0) (- face (rb-heading world)) +double_0)))
		(mind-on mind world robot rb_dt +double_1 +double_1) (. world :step rb_dt))
	(list (/ (third (. world :place 0)) +double_4) (rb-heading world)))
(bind '((rb_all &ignore) (rb_half &ignore) (rb_back &ignore) (rb_held rb_turned) (& rb_stepped))
	(map (lambda ((kind pace face)) (rb-asked kind pace face)) (list (list +crew_worker +double_1 +double_0) (list +crew_worker +double_1/2 +double_0) (list +crew_roller +double_-1/2 +double_0)
		(list +crew_roller +double_0 +double_1) (list +crew_worker +double_0 +double_1))))
(assert-true (cat "half its pace is about half as fast, " (str (list (n2f rb_half) (n2f rb_all)))) (< +double_1/3 (/ rb_half rb_all) (const (n2d 0.75))))
(assert-true "one on wheels backs" (< rb_back +double_-1/2))
(assert-true "it holds, and turns to face as it is asked" (and (< (abs rb_held) +double_1/10) (< (abs (- rb_turned +double_1)) +double_1/4)))
(assert-true "and one on feet turns so" (< (abs (- rb_stepped +double_1)) +double_1/4))

;a race: three at the grid, that stand, go, come home and are at another grid.
;They are moved on by hand, who comes in when being said here
(defq rb_long (course-long rb_course) rb_racers (Squad rb_course (list (list +crew_crab) (list +crew_roller) (list +crew_stilts))) rb_them (get :runners rb_racers) rb_race (Race rb_racers 2)
	rb_stages (lambda (secs) (defq turns 0) (times (n2i (/ secs rb_dt)) (if (. rb_race :step rb_dt) (++ turns))) turns))
(assert-list-eq "at the grid the first is at the front" '(0 1 2) (sort (. rb_race :order) (const -)))
(assert-true "and all are clear of each other" (every (lambda (a) (every (lambda (b) (or (eql a b) (> (vec-dist (. a :place) (. b :place)) +double_1))) rb_them)) rb_them))
(assert-eq "they stand at it for a while" +heat_ready (progn (rb_stages +double_1) (get :stage rb_race)))
(assert-eq "and are off, once" 1 (rb_stages +double_3))
;over the line by itself
(defq rb_first (second rb_them))
(. rb_first :put (- rb_long (const (n2d 1.2))) +double_0 (list))
(def rb_first :lap_time +double_10)
(times 240 (if (= (get :laps rb_first) 0) (. rb_first :step rb_dt)))
(assert-true "one that crosses the line has been round, and in what time is known" (and (= (get :laps rb_first) 1) (> (get :lap_last rb_first) +double_10) (= (get :lap_best rb_first) (get :lap_last rb_first)) (< (get :far rb_first) +double_2)))
(def (third rb_them) :far +double_10)
(assert-list-eq "who has been round is ahead, then who is further on" '(1 2 0) (. rb_race :order))
(def rb_first :laps 2)
(rb_stages +double_1)
(def (first rb_them) :laps 2)
(rb_stages +double_1)
(assert-list-eq "those who are home are in the order they came" '(1 0 2) (. rb_race :order))
(assert-true "with their times" (< (. rb_race :time_of 1) (. rb_race :time_of 0)))
(assert-eq "one that is not has none" :nil (. rb_race :time_of 2))
(def (third rb_them) :laps 2 :armour +double_1)
(rb_stages +double_1)
(assert-eq "it is over once all are home" +heat_over (get :stage rb_race))
(rb_stages +double_10)
(assert-true "and there is another, all of them fresh" (and (= (get :number rb_race) 2) (every (# (and (= (get :laps %0) 0) (= (. %0 :hurt) +double_0))) rb_them)))
(assert-true "the last at the front, the first at the back" (> (get :far (third rb_them)) (get :far rb_first)))
(assert-list-eq "a time is told to a tenth" '("0.0" "41.2" "1:04.5") (map (# (time-text (n2d %0))) '(0.0 41.25 64.53)))

;the drones: they come in from far off, keep about the squad, clear of each
;other and over the course, and one that is hit falls, till another comes for it
(import "apps/demos/robots/drone.inc")
(assert-list-eq "a drone has a mesh for each of its parts" (map! (const (lambda () 0)) '() 0 +drone_size) (map (# (% (length %0) (* 3 +corner_size))) (drone-meshes)))
(defq rb_sky (Drones rb_course 7) rb_mates (list (course-at rb_course +double_2) (course-at rb_course +double_4)) rb_apart_least +double_10 rb_low +double_10)
(. rb_sky :many 4 +double_0)
(defun rb-fly (frames)
	(times frames (. rb_sky :step rb_dt +double_3 rb_mates)))
(assert-true "they come in from far off" (every (# (> (vec-dist (first %0) (first rb_mates)) (const (n2d 25)))) (get :fliers rb_sky)))
(rb-fly 500)
(times 60
	(rb-fly 5)
	(defq places (map (const first) (get :fliers rb_sky)))
	(each (lambda (a) (defq i (!)) (setq rb_low (min rb_low (- (second a) (second (first rb_mates)))))
		(each (# (if (/= i (!)) (setq rb_apart_least (min rb_apart_least (vec-dist a %0))))) places)) places))
(assert-true "and keep about the squad" (every (# (< (vec-dist (first %0) (first rb_mates)) (const (n2d 20)))) (get :fliers rb_sky)))
(assert-true "clear of each other" (> rb_apart_least (const (n2d 0.75))))
(assert-true "and over the course" (> rb_low +double_1/2))
;the course is stood clear of, on the hardest there is, its lamp posts too
(defq rb_steep (course-plan "first light" (dec +grades)) rb_wasps (Drones rb_steep 11) rb_touch 0)
(. rb_wasps :many 6 +double_0)
(times 900
	(defq far (* (n2d (!)) rb_dt +double_2))
	(. rb_wasps :step rb_dt far (list (course-at rb_steep far)))
	(each (# (if (nempty? (. (get :world rb_wasps) :near (first %0) +double_1/4)) (++ rb_touch))) (get :fliers rb_wasps)))
(assert-eq "none flies into the course" 0 rb_touch)
(assert-true "nor thinks to go into it" (every (# (empty? (. (get :world rb_wasps) :near (elem-get %0 +flier_to) +double_1/4))) (get :fliers rb_wasps)))
(assert-true "it is the one it is pointed at by" (= 2 (. rb_sky :under (nums-add (first (third (get :fliers rb_sky))) (doubles +double_0 +double_10 +double_0)) (doubles +double_0 +double_-1 +double_0) +double_0)))
(defq rb_near (. rb_sky :heard (first (third (get :fliers rb_sky))) (doubles +double_1 +double_0 +double_0)) rb_far (. rb_sky :heard (const (doubles (n2d 400) +double_0 +double_0)) (doubles +double_1 +double_0 +double_0)))
(assert-true "the one that is near is the loudest" (every (# (>= (first (third rb_near)) (first %0))) rb_near))
(assert-true "one far off is not heard, and is on its side" (every (# (and (< (first %0) +rb_trace) (< (second %0) (const (n2d -0.9))))) rb_far))
(. rb_sky :hit 2 (doubles +double_5 +double_0 +double_0))
(assert-eq "one that is hit flies no more" :nil (. rb_sky :flying? 2))
(times 60 (unless (elem-get (third (get :fliers rb_sky)) +flier_burning) (rb-fly 5)))
(assert-true "its fans have run down" (< (first (third (. rb_sky :heard (first (third (get :fliers rb_sky))) (doubles +double_1 +double_0 +double_0)))) +rb_trace))
(assert-true "it is down, and at rest" (and (< (second (first (third (get :fliers rb_sky)))) (+ (second (first rb_mates)) +double_1)) (< (vec-length (second (third (get :fliers rb_sky)))) +double_1/2)))
(rb-fly 180)
(assert-true "and another comes in for it" (. rb_sky :flying? 2))
(defq rb_shot (. rb_sky :many 1 +double_0))
(assert-eq "those too many are picked, each the once" 3 (length (filter (# (. rb_sky :flying? %0)) (unique (sort rb_shot (const -))))))
(each (# (. rb_sky :hit %0 (doubles +double_0 +double_-5 +double_0))) rb_shot)
(rb-fly 400)
(assert-eq "and none comes in for them" 1 (length (get :fliers rb_sky)))
(assert-eq "one takes more than a shot of a light gun" :nil (. rb_sky :hit 0 (doubles +double_1 +double_0 +double_0) +double_1))

;the arms: a gun that is on the back of each does not shoot what it is on, it
;turns to what it is told of and hits that, and one on either side does not
(import "apps/demos/robots/fight.inc")
(defq rb_open_sky (course-world (list)) rb_up (doubles +double_0 +double_1 +double_0))
(assert-true "any squad has no more than there may be" (<= (length +squad_first) +squad_most))
(assert-true "none has a gun too heavy for it" (every (lambda (fits class) (every (# (<= (elem-get (elem-get +weapons %0) +gun_class) (n2d class))) fits)) +crew_fits +crew_class))
(assert-error "and can not be given one" (crew-fitted +crew_worker (list +weapon_cannon)) "A gun too heavy")
;what is seen of each that a gun of its could shoot, none of it in the way of one
;that lifts as much as its field of fire says, all the way round
(assert-true "and none shoots through its own beacon, or its head as far to a side as that turns"
	(every (lambda (kind)
		(defq meshes (look-meshes kind) look (elem-get +crew_looks kind) rows (# (map (# (slice %0 0 3)) (partition (nums-convert %0 (doubles)) 12)))
			lamp (doubles-of (elem-get look +look_beacon)) places (map (# (nums-add %0 lamp)) (rows (elem-get meshes +droid_beacon))))
		(every (lambda (battery)
			(defq make (elem-get battery +battery_make) axle (nums-add (elem-get battery +battery_at) (doubles +double_0 (elem-get make +make_high) +double_0)))
			(every (lambda (i)
				(defq yaw (* (n2d i) +yaw_way) lift (battery-least (elem-get battery +battery_fire) yaw))
				(elem-set battery +battery_yaw yaw)
				(elem-set battery +battery_lift lift)
				(every (lambda ((from way))
					(every (lambda (place)
						(defq off (nums-sub place from) along (nums-dot off way))
						(or (< along +double_0) (> (vec-length (nums-sub off (nums-scale way along))) (elem-get make +make_radius)))) places))
					(battery-muzzles battery (const (doubles +double_0 +double_0 +double_0)) (quat-unity)))) (map! (# (* 8 (!))) '() 0 (/ +yaw_ways 8))))
			(crew-batteries kind (crew-fitted kind)))) (map! (const !) '() 0 +crew_size)))
(assert-list-eq "as many guns as places on each of the crew" (map (const length) +crew_mounts) (map (const length) +crew_fits))
(times +crew_size
	(defq kind (!) reached (list))
	(each (lambda (battery fit)
			(defq gunner (Gunner battery) shots (Shots) hit :nil at (doubles +double_0 +double_1 +double_0) weapon (get :weapon gunner)
				;one of two has what is on its own side
				targets (list (list (doubles (if (< (n2d (first (elem-get fit +fitted_at))) +double_0) +double_-6 +double_6) +double_4 +double_2) (doubles +double_0 +double_0 +double_0) +double_1/3)))
			;full, and never more shots at once than its charge has
			(def (get :charge gunner) :level +double_1)
			(defq fired 0)
			(times 240
				(each (lambda ((from way mark)) (++ fired) (. shots :fire from way +side_ours weapon mark)) (. gunner :step rb_dt at (quat-unity) targets rb_open_sky))
				(each (lambda ((side of place way which &ignore)) (if (eql which 0) (setq hit :t))) (. shots :step rb_dt (list targets (list)) rb_open_sky)))
			(push reached (and hit (> fired 0) (< (get :level (get :charge gunner)) +double_1))))
		(crew-batteries kind (crew-fitted kind)) (crew-fitted kind))
	(assert-true (cat "each gun of the " (first (elem-get +crew_frames kind)) " hits what flies by it, and spends its charge") (every (# %0) reached)))
(defq rb_boxes (crew-batteries +crew_launcher (crew-fitted +crew_launcher)) rb_alone (first (crew-batteries +crew_launcher (list (first (crew-fitted +crew_launcher)))))
	rb_least (lambda (battery x) (battery-least (elem-get battery +battery_fire) (first (battery-aim battery (doubles +double_0 +double_0 +double_0) (quat-unity) (doubles x +double_0 +double_-1/10))))))
(assert-true "one of two boxes side by side fires over the other, and level where that is not" (and (> (rb_least (first rb_boxes) +double_-10) +double_1/4) (> (rb_least (second rb_boxes) +double_10) +double_1/4)
	(< (rb_least (first rb_boxes) +double_10) +double_1/10) (< (rb_least (second rb_boxes) +double_-10) +double_1/10)))
(assert-true "and one alone is as it was" (< (rb_least rb_alone +double_-10) +double_1/10))
(assert-true "nor does either turn into the other, or lift not to" (every (# (= (reduce (const max) (elem-get %0 +battery_clear)) (reduce (const max) (elem-get rb_alone +battery_clear)))) rb_boxes))
;the fields of fire a farm makes, as another task has them: none asked for twice,
;and the guns the same by them
(defq rb_two (list +crew_brawler +crew_hound) rb_had (map (# (arms-ways %0 :nil)) rb_two) rb_guns (map (# (str (crew-batteries %0 (crew-fitted %0)))) rb_two))
(assert-true "of arms made none are wanted" (empty? (arms-wanted (map (const list) rb_two))))
(clear *arm_ways*)
(assert-list-eq "of none made, all, and a drone's" (push (map (const identity) rb_two) +crew_size) (map (const first) (arms-wanted (map (const list) rb_two))))
(each (# (arms-had %0 :nil %1)) rb_two rb_had)
(assert-list-eq "given, only the drone's" (list +crew_size) (map (const first) (arms-wanted (map (const list) rb_two))))
(assert-list-eq "and their guns are the same" rb_guns (map (# (str (crew-batteries %0 (crew-fitted %0)))) rb_two))

(defq rb_gunner (Gunner (drone-battery)) rb_wall (course-world (list (list (doubles +double_0 +double_0 +double_2) (doubles +double_10 +double_10 +double_1/10) :nil))))
(assert-eq "a drone shoots at what is under it" 0 (. rb_gunner :pick (doubles +double_0 +double_4 +double_0) (quat-unity) (list (list (doubles +double_0 +double_0 +double_4) rb_up +double_1/3)) rb_open_sky))
(defq rb_two (list (list (doubles +double_2 +double_0 +double_5) rb_up +double_1/3) (list (doubles +double_-2 +double_0 +double_4) rb_up +double_1/3)))
(assert-list-eq "the nearest of two, or one a little further that it favours" '(1 0) (map (# (. rb_gunner :pick (doubles +double_0 +double_4 +double_0) (quat-unity) rb_two rb_open_sky %0)) (list 1 0)))
(assert-eq "never through its own fans" :nil (. rb_gunner :pick (doubles +double_0 +double_0 +double_0) (quat-unity) (list (list (doubles +double_0 +double_8 +double_1) rb_up +double_1/3)) rb_open_sky))
(assert-eq "nor through a wall" :nil (. rb_gunner :pick (doubles +double_0 +double_0 +double_0) (quat-unity) (list (list (doubles +double_0 +double_-1 +double_4) rb_up +double_1/3)) rb_wall))
(assert-list-eq "a shot takes as much as it is big round: a light one, a twin's, a small missile, a heavy one, one of two, a missile and a drone's, tenths" '(10 10 36 24 24 56 10)
	(map! (# (n2i (* (gun-harm (!)) +double_10))) '() 0 +weapon_size))
;what each gun fires leaves from the ends of its own barrels, as they are drawn, all
;of those that go together side by side
(each (lambda ((kind &optional weapons))
	(defq runner (. (Runner rb_course kind weapons) :put +double_2 +double_0 (list)) place (. runner :place) near (list))
	(each (# (def (get :charge %0) :level +double_1)) (get :gunners runner))
	(times 400
		(each (lambda ((weapon shots))
				(when (nempty? shots)
					(enum-bind +gun (elem-get +weapons weapon) reach lines tiers salvo)
					(defq guns (nums-convert (second (some (# (if (= (first %0) (arm-shape weapon +mount_gun)) %0)) (droid-instances (list (. runner :pose))))) (doubles))
						ends (apply (const cat) (map (lambda (gun)
							(defq at (slice gun 0 3) turn (cat (slice gun 7 8) (slice gun 4 7)))
							(apply (const cat) (map (lambda (x) (map (# (nums-add at (quat-vec3-rot turn (doubles (n2d x) (n2d %0) reach)))) tiers)) lines))) (partition guns 8))))
					(push near (and (= (length shots) (if salvo (length lines) 1))
						(every (lambda ((from & &ignore)) (some (# (< (vec-dist from %0) (const (n2d 0.004)))) ends)) shots)))))
			(. runner :shoot rb_dt (map (# (list (nums-add place (doubles %0 +double_3 +double_4)) (doubles +double_0 +double_0 +double_0) +double_1/3)) (list +double_-3 +double_0 +double_3)) rb_open_sky)))
	(assert-true (cat "the " (first (elem-get +crew_frames kind)) " shoots from its barrels") (and (nempty? near) (every (# %0) near)))) +squad_first)
;the fight, of the light ones, as all of them leave the drones no time: shots of both
;sides, and drones brought down that lie and then blow up, no view there
(defq rb_squad (Squad rb_course (slice +squad_first 0 4)) rb_fight (. (Fight rb_squad (Drones rb_course 5)) :many 4 +double_0) rb_did (map! (const (lambda () 0)) '() 0 +deed_size) rb_both (list 0 0))
(times 900
	(defq at (map (# (. %0 :place)) (get :runners rb_squad)))
	(. (get :drones rb_fight) :step rb_dt +double_0 at)
	(each (lambda ((deed & & side of))
			(elem-set rb_did deed (inc (elem-get rb_did deed)))
			(if (= deed +deed_fires) (elem-set rb_both side (inc (elem-get rb_both side))))) (. (. rb_fight :step rb_dt) :deeds)))
(assert-true "both sides shoot" (every (# (> %0 0)) rb_both))
(defq rb_hit (first (get :runners rb_squad)) rb_blown :nil)
(def rb_hit :armour +double_1 :wreck +double_0)
(assert-true "one that is shot is hurt" (> (. rb_hit :hurt) +double_1/2))
(assert-eq "the last of it is the end" :t (. rb_hit :hit (. rb_hit :place) (doubles +double_0 +double_-1 +double_0) +double_2))
(assert-eq "nothing shoots at it then" :nil (. rb_hit :target))
(times 200 (unless rb_blown (. rb_hit :step rb_dt) (setq rb_blown (get :blown rb_hit))))
(assert-true "it blows up, and is gone, its place where it did" (and rb_blown (. rb_hit :gone?) (< (vec-dist rb_blown (. rb_hit :place)) +double_1/10) (not (. rb_hit :target))))
(times 200 (if (. rb_hit :gone?) (. rb_hit :step rb_dt)))
(assert-true "then it is back at the start, whole" (and rb_blown (= (. rb_hit :hurt) +double_0) (. rb_hit :target) (< (get :far rb_hit) +double_2)))
;one down in a pit is not on the ground, whatever else its world has room for
(defq rb_dip (course-plan "first light" 4) rb_pit (some (# (if (= (elem-get %0 +piece_kind) +kind_pit) (!))) rb_dip) rb_deep +double_0
	rb_down (. (Runner rb_dip +crew_worker) :put (* +piece_long (+ (n2d rb_pit) +double_1/2)) +double_0))
(times 180 (. rb_down :step rb_dt) (setq rb_deep (min rb_deep (second (. rb_down :place)))) (if (get :crashed rb_down) (setq rb_deep :nil)) (unless rb_deep (setq rb_deep +double_10)))
(assert-true "one that goes down in a pit is not done for" (and (< rb_deep +double_-1/10) (= (get :wreck rb_down) +double_0)))
;one that goes over the edge comes down on the ground and is done for there, and
;it too is back at the start; but where it fell, if it is mended before it blows up
(defq rb_far (const (n2d 17)) rb_beside (* +piece_half (const (n2d 1.4))) rb_edge (. (Runner (course-plan "elm" 0) +crew_roller) :put rb_far rb_beside) rb_crash :nil rb_low +double_10 rb_was +double_0)
(times 300 (unless rb_crash (. rb_edge :step rb_dt) (setq rb_was (get :far rb_edge) rb_crash (get :crashed rb_edge))))
(assert-true "over the edge it lands on the ground, off the course" (and rb_crash (< (neg +ground_down) (second rb_crash) +double_0)))
(assert-true "and there it burns, limp, and is shot at no more" (and (= (. rb_edge :hurt) +double_1) (not (. rb_edge :target)) (not (. rb_edge :gone?))))
(setq rb_blown :nil)
(times 400 (when (or (. rb_edge :gone?) (> (get :wreck rb_edge) +double_0)) (. rb_edge :step rb_dt) (if (get :blown rb_edge) (setq rb_blown (get :blown rb_edge))) (unless rb_blown (setq rb_low (min rb_low (second (. rb_edge :place)))))))
(assert-true "it does not go through it, and blows up" (and rb_blown (> rb_low (neg +ground_down))))
(assert-true "then it is whole, at the start of the course" (and (= (. rb_edge :hurt) +double_0) (= (get :falls rb_edge) 1) (> (second (. rb_edge :place)) +double_0) (< (get :far rb_edge) +double_2)))
(. rb_edge :put rb_far rb_beside)
(setq rb_crash :nil)
(times 300 (unless rb_crash (. rb_edge :step rb_dt) (setq rb_crash (get :crashed rb_edge))))
(assert-true "mended as it burns there it is back at once, where it fell" (and rb_crash (. rb_edge :mend) (. rb_edge :step rb_dt) (< (abs (- (get :far rb_edge) rb_was)) (* +double_2 +piece_long)) (not (. rb_edge :aground?)) (= (get :wreck rb_edge) (. rb_edge :hurt) +double_0) (> (second (. rb_edge :place)) +double_0)))
(. rb_hit :put (- (course-long rb_course) +double_1/2) +double_0 (list))
(def rb_hit :armour +double_1)
(. rb_hit :step rb_dt)
(assert-true "one that comes to the end is at the start again, whole" (and (= (. rb_hit :hurt) +double_0) (< (get :far rb_hit) +double_2)))
(. rb_hit :put (- (course-long rb_course) +double_1/2) +double_0 (list))
(. rb_hit :hit (. rb_hit :place) (doubles +double_0 +double_-1 +double_0) (const (n2d 100)))
(. rb_hit :step rb_dt)
(assert-true "but not one that is done for, that blows up there" (and (= (. rb_hit :hurt) +double_1) (> (get :far rb_hit) +double_10)))
(assert-true "one that burns is made whole by a hand from above, and is seen to be" (and (. rb_fight :mend 0) (= (. rb_hit :hurt) +double_0) (. rb_hit :target)
	(some (# (= (first %0) +deed_mends)) (. rb_fight :deeds))))
(assert-true "one that is whole is not mended" (not (. rb_fight :mend 0)))
(elem-set rb_did +deed_mends 1)
;where there is room for one at a time the one behind waits, and nowhere else
(defq rb_waits (lambda (kind)
	(defq pieces (map! (# (list (if (= (!) 1) kind +kind_flat) (!) +double_0 0 0 0 (!) +way_north 1 0)) '() 0 3)
		pair (map (# (. (. (Runner pieces +crew_crab) :put %0 +double_0 (list)) :tell +told_walk)) (list (const (n2d 7.5)) (const (n2d 9.2)))))
	(map (# (if (get :waits (. %0 :wait pair)) 1 0)) pair)))
(assert-list-eq "the one behind waits at a beam, and not at a bridge or on a flat" '((1 0) (0 0) (0 0)) (map rb_waits (list +kind_beam +kind_tunnel +kind_flat)))
;one with a mate stood in its way goes round it by another lane, but not where the
;square ahead has no floor there
(defq rb_lined (lambda (kind)
	(defq squad (Squad (map! (# (list (if (= (!) 1) kind +kind_flat) (!) +double_0 0 0 0 (!) +way_north 1 0)) '() 0 3) (list (list +crew_crab) (list +crew_crab))))
	(bind '(mate runner) (get :runners squad))
	(. mate :put (const (n2d 6.8)) +double_0 (list))
	(. (. runner :put (const (n2d 4.3)) +double_0 (list)) :tell +told_walk)
	(times 20 (. squad :step rb_dt))
	(abs (n2d (mind-keep (get :mind runner) +keep_lane)))))
(assert-true "one goes round a mate by another lane on a flat" (> (rb_lined +kind_flat) +double_1/5))
(assert-true "and keeps to the middle with a beam ahead" (< (rb_lined +kind_beam) +double_1/10))
;the charge packs: those of a course, and what one does
(defq rb_packed (course-plan "elm" 0) rb_flats (map! (# (list +kind_flat 7 +double_0 0 (if (= (!) 1) +state_pack +state_none) 0 (!) +way_north 1 0)) '() 0 3)
	rb_packs (Packs rb_flats) rb_taker (. (Runner rb_flats +crew_crab) :put (const (n2d 12)) +double_0 (list)))
(assert-list-eq "a course has a pack on every third square of it" (list 3 5 8) (cat (list (length (filter (# (piece-pack %0)) rb_packed))) (slice (filter (# (piece-pack (elem-get rb_packed %0))) (map! (const !) '() 0 (length rb_packed))) 1 3)))
(assert-true "each on its own square, over its floor" (every (lambda (piece) (defq at (piece-pack piece))
	(or (not at) (and (< (vec-dist at (piece-middle piece)) +piece_long) (> (second at) (second (piece-middle (elem-set (cat piece) +piece_rise 0))))))) rb_packed))
(assert-list-eq "one that is whole goes by it" '(0 1) (list (length (. rb_packs :step rb_dt (list rb_taker))) (length (. rb_packs :spots))))
(def rb_taker :armour +double_1)
(def rb_fight :packs rb_packs)
(assert-list-eq "one that is hurt has it" '(1 0) (list (length (. rb_packs :step rb_dt (list rb_taker))) (length (. rb_packs :spots))))
(assert-true "and is better for it, not whole" (< +double_1/3 (. rb_taker :hurt) +double_1/2))
(. rb_packs :step (const (n2d 19)) (list rb_taker))
(assert-eq "it is gone a while" 0 (length (. rb_packs :spots)))
(. rb_packs :step +double_2 (list))
(assert-eq "and then there again" 1 (length (. rb_packs :spots)))
(. rb_hit :put +double_1 +double_0 (list))
(def rb_hit :armour +double_1)
(elem-set (first (get :all rb_packs)) +pack_at (. rb_hit :place))
(. rb_fight :step +double_0 0)
(if (some (# (= (first %0) +deed_charges)) (. rb_fight :deeds)) (elem-set rb_did +deed_charges 1))
(assert-true "all there is to a fight comes of it" (every (# (> %0 0)) rb_did))
(. (get :shots rb_fight) :fire rb_up rb_up +side_ours +weapon_light :nil)
(defq rb_before (list (length (get :all (get :shots rb_fight))) (length (. rb_packs :spots))))
(. rb_fight :fresh)
(assert-true "a new race has every pack there again, and no shot of the last" (and (> (first rb_before) 0) (= (second rb_before) 0)
	(= (length (. rb_packs :spots)) (length (get :all rb_packs))) (empty? (get :all (get :shots rb_fight)))))

;one that is hurt is told so and where a pack is, and goes to it; and round the inside of a
;corner, where the pack after it draws it, it gets on
(defq rb_pulled (lambda (hurt from side)
	(defq pieces (course-plan "elm" 1) packs (Packs pieces) runner (. (. (Runner pieces +crew_crab) :put (n2d from) (n2d side) (list)) :tell +told_walk) had 0 lane +double_0)
	(def runner :armour (* (- +double_1 hurt) (get :full runner)))
	(defq is_hurt (mind-keep (get :mind (. runner :packs (. packs :spots))) +keep_hurt))
	(times (* 60 9)
		(. runner :packs (. packs :spots))
		(. runner :step rb_dt)
		(setq had (+ had (length (. packs :step rb_dt (list runner)))))
		(if (= had 0) (setq lane (max lane (abs (mind-keep (get :mind runner) +keep_lane))))))
	(list is_hurt had lane (get :far runner) (get :helped runner) (reduce (const max) (map (const second) (partition (get :troubles runner) 2)) 0))))
(bind '((rb_is_hurt rb_hurt_had rb_hurt_lane rb_hurt_far &rest rb_hurt_trouble) (& rb_whole_had rb_whole_lane &ignore)) (map rb_pulled (list +double_1/2 +double_0) '(28 28) '(0 0)))
(assert-eq "one that is hurt senses how much" +double_1/2 rb_is_hurt)
(assert-list-eq "it has the next pack there is, and one that is whole has none" '(1 0) (list rb_hurt_had rb_whole_had))
(assert-true "it goes to a side for it, and one that is whole does not" (> rb_hurt_lane +double_1 rb_whole_lane))
(bind '(& rb_in_had & rb_in_far &rest rb_in_trouble) (rb_pulled +double_1/2 34.5 -2.4))
(assert-list-eq "round the inside of a corner to it it gets on, with no help" '(1 :t (0 0)) (list rb_in_had (> rb_in_far (const (n2d 40))) rb_in_trouble))
;a net that sensed less is widened to what there is to sense now, and acts just the same
(defq rb_less 4 rb_was (nn-model (cat (list (list :input (- +sense_size rb_less))) (map (# (list :dense %0 :tanh)) +robot_wide) (list (list :dense (inc +act_size) :none) (list :loss :mse))) :floats)
	rb_params (nn-init rb_was) rb_wide (net-widen rb_model rb_params) rb_seen (map! (# (n2f (sin (n2d (!))))) '() 0 +sense_size))
(defun rb-acts (model params seen)
	; (rb-acts model params seen) -> floats
	(cat (nn-forward model (nn-net model params) (apply (const floats) seen) (nn-scratch model))))
(assert-true "a net that sensed less acts as it did when it is widened" (every (const =) (rb-acts rb_was rb_params (slice rb_seen 0 (- +sense_size rb_less))) (rb-acts rb_model rb_wide rb_seen)))
(assert-true "one that is as wide is as it was" (eql rb_wide (net-widen rb_model rb_wide)))
(assert-eq "and one of another make is no net of theirs" :nil (net-widen rb_model (slice rb_params 0 -2)))

(defq rb_back (course-turned rb_packed) rb_twice (course-turned rb_back))
(assert-list-eq "a course the other way is of the same squares, from its end" (rmap (const (# (slice %0 +piece_east +piece_way))) rb_packed) (map (const (# (slice %0 +piece_east +piece_way))) rb_back))
(assert-true "and is gone over by the same places" (every (# (< (vec-dist (course-at rb_packed (* %0 (course-long rb_packed))) (course-at rb_back (* (- +double_1 %0) (course-long rb_packed)))) (const (n2d 0.01))))
	(list +double_1/10 +double_1/5 +double_1/3 +double_1/2 (const (n2d 0.77)))))
(assert-list-eq "turned twice it goes as it did" (map (const (# (slice %0 +piece_way (inc +piece_rise)))) rb_packed) (map (const (# (slice %0 +piece_way (inc +piece_rise)))) rb_twice))
;its school, a small one: all of its lessons are met, a turn is learnt from, and
;an exam says of each kind how it went
(import "apps/demos/robots/school.inc")
;one of them on two legs, that is soonest down if it is put on its feet badly, or
;its motors are told what another's are: none here has as many legs as there may be
(defq rb_crew (list +crew_worker +crew_brawler))
(ifn (defq rb_school (school-make rb_crew 32 1)) (test-skip "the school of robots" "this node has no GPU that builds it")
	(defq rb_to (last (elem-get rb_school +school_levels)) rb_said (school-turn rb_school 0 (map (const (lambda (&ignore) (const (n2d 0.0005)))) rb_crew) rb_to) rb_minds (school-minds rb_school))
	(assert-eq "as many robots as there are squads of as many" 64 (school-many rb_school))
	(assert-true "each kind learns from a turn, a network of its own" (every (# (every (# (< (const (n2d -1000)) %0 (const (n2d 1000)))) %0)) rb_said))
	(assert-list-eq "what each kind keeps is by itself" '(32 32) (map (const length) rb_minds))
	(assert-true "each robot is somewhere on the courses" (every (# (every (# (<= +double_0 (elem-get %0 +keep_far) (* +piece_long (n2d (* 2 rb_to))))) %0)) rb_minds))
	(assert-true "some of each went on" (every (# (some (# (> (elem-get %0 +keep_metres) +double_1/10)) %0)) rb_minds))
	(assert-true "some of each are asked for less than all they can" (every (# (some (# (> (elem-get %0 (+ +keep_asked +ask_hold)) +double_0)) %0)) rb_minds))
	(assert-true "and none does better than just as it is asked" (every (# (every (# (every (const <=) (slice %0 +keep_obeyed (+ +keep_obeyed +ask_size)) (slice %0 +keep_asked (+ +keep_asked +ask_size)))) %0)) rb_minds))
	(assert-true "some carry something" (some (# (some (# (> (elem-get %0 +keep_load) +double_0)) %0)) rb_minds))
	(assert-true "in lessons half of each kind go over their course the other way" (every (# (< 4 (length (filter (# (> (elem-get %0 +keep_far) (* +piece_long (n2d rb_to)))) %0)) 28)) rb_minds))
	(defq rb_marks (cat (school-exam rb_school 0 rb_to 12 +sit_among) (school-exam rb_school 0 rb_to 12 +sit_alone)))
	(each (lambda (marks)
			(assert-list-eq "an exam has a mark for each kind of piece" (map! (const !) '() 0 +kind_size) (map (const first) marks))
			(assert-true "and no more are marked than sat it" (<= 1 (reduce (# (+ %0 (elem-get %1 +marks_cleared) (elem-get %1 +marks_fell) (elem-get %1 +marks_stuck))) marks 0) 32)))
		rb_marks)
	(assert-true "in an exam each is to do all it can, with nothing to carry" (every (# (every (# (and (= (elem-get %0 +keep_pace) +double_1) (= (elem-get %0 +keep_load) +double_0))) %0)) (school-minds rb_school)))
	(assert-true (cat "and none falls over and over where it is put: " (str (map (# (reduce (# (max %0 (elem-get %1 +keep_falls))) %0 +double_0)) (school-minds rb_school))))
		(every (# (every (# (< (elem-get %0 +keep_falls) +double_10)) %0)) (school-minds rb_school)))
	(assert-list-eq "its networks are of the length theirs is" (map (const (lambda (&ignore) (length (nn-init rb_model)))) rb_crew) (map (# (length (first %0))) (school-nets rb_school)))
	;one begun again from what it had learnt is as it was, and the other let be
	(defq rb_had (school-nets rb_school))
	(school-again rb_school 1 (first rb_had))
	(assert-list-eq "one of them begun again has what it is given" '(:t :t) (map (# (every (const =) (first %0) (first (first rb_had)))) (school-nets rb_school)))
	(school-free rb_school))
;its trainer, apps/demos/robots/train.lisp: how it says how an exam went
(import "apps/demos/robots/train.lisp")
(defq rb_exams (list (map (# (list %0 0 0 0 +double_0)) (map! (const !) '() 0 +kind_size))) rb_one (elem-get (first rb_exams) +kind_beam))
(elem-set rb_one +marks_cleared 3)
(elem-set rb_one +marks_fell 1)
(assert-eq "three in four of an exam, in thousandths of a hundred" 75000 (train-score rb_exams))
(assert-eq "of no exam none" 0 (train-score (list)))
;how near they did to what they were asked, and what the best are chosen by
(defq rb_two (map (lambda (asked obeyed) (elem-set (elem-set (fill (cap +keep_size (doubles)) +keep_size +double_0) (+ +keep_asked +ask_slow) asked) (+ +keep_obeyed +ask_slow) obeyed)) (list +double_3 +double_1) (list +double_1 +double_1)))
(assert-list-eq "two in four done as asked" '(0 50000 0) (train-obeyed rb_two))
(assert-list-eq "none asked, none done" '(0 0 0) (train-obeyed (list)))
(assert-eq "three parts of what is cleared and one of doing as asked" 80000 (train-worth 90000 '(60000 50000 40000)))
(assert-eq "three packs had of the four it came by, hurt" 75000 (train-packs (list (elem-set (elem-set (cat (first rb_two)) +keep_charges +double_3) +keep_missed +double_1))))
(assert-eq "none come by, none had" 0 (train-packs rb_two))
;what it goes on from is as many as it is to train
(assert-eq "one that has kept nothing of so many goes on from nothing" :nil (train-had (map! (const !) '() 0 (inc +crew_size))))
;one that is another robot than it was has nothing of what is kept, the rest all of theirs
(assert-list-eq "one that is another now begins anew" '((90 :nil) ((1) :nil) 2 3 ((:step 0 1 5) (:measure 1 ((0 7)))))
	(train-known (list '(90 80) '((1) (2)) 2 3 '((:step 0 1 5) (:step 1 1 6) (:measure 1 ((0 7) (1 8)))) '("worker" "scout")) '("worker" "hound")))
(assert-list-eq "and of each kind of piece, those met" (map! (# (if (= (!) +kind_beam) 75 -1)) '() 0 +kind_size) (train-kinds rb_exams))
