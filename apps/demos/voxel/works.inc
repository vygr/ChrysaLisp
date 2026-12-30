;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the works: a machine of marbles in a hall of voxels, all of it shapes of
; parts, lib/nest/shape.inc, moved by lib/physics, ./tumble.inc. Balls roll
; down four half pipes and along a trough to a wheel, that lifts them in its
; cups and throws them back to the top. A ball starts a curl of dominoes,
; that stand themselves up again once all are down, as a wall of blocks does
; that has been knocked over.
;
; What is met is a few boxes to each shape that never moves, (. tumble
; :wall), and the wheel is only seen: a ball in a cup of it is carried.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/scalar.inc")
(import "./stander.inc")

;the shapes of it
(enums +works 0
	(enum marble steel pipe trough shaft post wheel cup stand hoop block block_dark)
	(group tile (enum tile_red tile_copper tile_gold tile_jade tile_blue tile_plum)))
(defq
	;where all of it is from: the middle of the hall's floor
	*works_at* (map (const n2d) '(512 128 512))
	;a pipe: half how long, how far down it goes a voxel along, how big a ball
	;is, how big round the pipe, and how far under its middle what it is cut in
	;goes, and how wide that is to each side; and the middle of the box it rolls on,
	;2 under the lowest of the pipe
	+pipe_long 83 +pipe_fall 0.12 +marble_big 4.5 +pipe_big 5.5 +pipe_deep 4 +pipe_wide 8 +pipe_floor -3.5
	;how far back they are, and the middle of each, x and up, and is it down to
	;the right; and the trough's, half its length and its fall
	+pipes_back -150 *pipes* '((-95 141 :nil) (-109 107 :t) (-95 72 :nil) (-109 38 :t))
	+trough_mid ''(44 11 :t) +trough_long 76 +trough_fall 0.04
	;where they turn: the middle of each, and does it open to the left
	+shaft_wide (n2d 11) +shaft_high (n2d 26)
	*shafts* '((-186 117 :nil) (-18 83 :t) (-186 48 :nil))
	;the posts that hold them up, x, and how far to each side
	*posts* '(-199 -5) +post_out 14 +post_high 80
	;the wheel: its middle, how far out its cups are, how many, how fast it goes
	;round, and how far its two sides are out
	+wheel_x 100 +wheel_y 97 +wheel_big 88 +wheel_cups 10 +wheel_speed (n2d 0.5) +wheel_side 10
	;how near the bottom a cup takes a ball, how near to it that is, how far past
	;the top it is thrown, to where, how long that takes, and how soon one
	;settles in its cup
	+cup_near (n2d 0.2) +cup_reach (n2d 13) +cup_throw (n2d 0.35) *throw_to* '(-30 153) +throw_time (n2d 0.7) +cup_settle +double_5
	+marbles 16
	;the curl: its middle, x and deep, how far out it begins and ends, how far
	;round it goes, and from where, and how far apart its tiles are
	+curl_x 96 +curl_z 78 +curl_out (n2d 100) +curl_in (n2d 30) +curl_round (n2d 13.5) +curl_from (n2d 3.3) +curl_apart (n2d 8.5)
	*tile_half* '(1.3 8 4.5)
	;how far before the first the ball that starts it waits, and how fast it goes
	+start_back (n2d 26) +start_speed (n2d 70)
	;the wall of blocks: where, half a block, how many in its first row
	+wall_x -115 +wall_z 60 +block 7 +wall_row 6 +block_apart (n2d 14.4)
	*works_shapes* (list
		(list (nest-shape (nest-part +nest_kind_ball +vox_mat_gold (list +marble_big))) :ball)
		(list (nest-shape (nest-part +nest_kind_ball +vox_mat_chrome '(5))) :ball)
		;a pipe is a bar of walnut, lined with brass
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_walnut (list +pipe_long +pipe_deep +pipe_wide) '(0 0 0) :nil :nil :nil 0.5)
			(nest-part +nest_kind_rod +vox_mat_brass (list +pipe_big (+ +pipe_long 4)) (list 0 +pipe_deep 0) +nest_join_cut 0 (quat-axis-angle (doubles +double_0 +double_0 +double_1) (/ +double_pi +double_2)))) :thing)
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_walnut (list +trough_long +pipe_deep +pipe_wide) '(0 0 0) :nil :nil :nil 0.5)
			(nest-part +nest_kind_rod +vox_mat_brass (list +pipe_big (- +trough_long 4)) (list 0 +pipe_deep 0) +nest_join_cut 0 (quat-axis-angle (doubles +double_0 +double_0 +double_1) (/ +double_pi +double_2)))) :thing)
		;where two meet, a box with no front, no top and no floor, and a round window to each side
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_lacquer '(11 19 12) '(0 0 0) :nil :nil :nil 1)
			(nest-part +nest_kind_box +vox_mat_brass '(11 30 9.5) '(3 0 0) +nest_join_cut)
			(nest-part +nest_kind_rod +vox_mat_brass '(7 30) '(1 0 0) +nest_join_cut 0 (quat-axis-angle (doubles +double_1 +double_0 +double_0) (/ +double_pi +double_2)))) :thing)
		(list (nest-shape (nest-part +nest_kind_rod +vox_mat_brass (list 1.5 +post_high)) (nest-part +nest_kind_ball +vox_mat_brass '(3.5) (list 0 +post_high 0) +nest_join_melt 2)
			(nest-part +nest_kind_cone +vox_mat_brass '(5 3 1.5) (list 0 (- 3 +post_high) 0) +nest_join_melt 2)) :thing)
		;a side of the wheel, its rim, its hub, and five rods through that
		(list (apply (const nest-shape) (cat
			(list (nest-part +nest_kind_ring +vox_mat_brass (list +wheel_big 2) '(0 0 0) :nil :nil (quat-axis-angle (doubles +double_1 +double_0 +double_0) (/ +double_pi +double_2)))
				(nest-part +nest_kind_ellipsoid +vox_mat_copper '(9 9 4) '(0 0 0) +nest_join_melt 3))
			(map (# (nest-part +nest_kind_rod +vox_mat_brass (list 1 (- +wheel_big 1)) '(0 0 0) :nil :nil (quat-axis-angle (doubles +double_0 +double_0 +double_1) (* (n2d %0) (/ +double_pi +double_5))))) '(0 1 2 3 4)))) :thing)
		(list (nest-shape (nest-part +nest_kind_ball +vox_mat_copper '(6.5)) (nest-part +nest_kind_ball +vox_mat_brass '(5.2) '(0 0 0) +nest_join_cut)
			(nest-part +nest_kind_box +vox_mat_brass '(9 5 9) '(0 5.5 0) +nest_join_cut)
			(nest-part +nest_kind_rod +vox_mat_brass (list 0.8 (- +wheel_side 6)) (list 0 -2 (- 0 +wheel_side -4)) :nil :nil (quat-axis-angle (doubles +double_1 +double_0 +double_0) (/ +double_pi +double_2)))
			(nest-part +nest_kind_rod +vox_mat_brass (list 0.8 (- +wheel_side 6)) (list 0 -2 (- +wheel_side 4)) :nil :nil (quat-axis-angle (doubles +double_1 +double_0 +double_0) (/ +double_pi +double_2)))) :thing)
		;what holds the wheel up
		(list (nest-shape (nest-part +nest_kind_cone +vox_mat_walnut (list 7 (/ +wheel_y 2) 3)) (nest-part +nest_kind_ball +vox_mat_walnut '(8) (list 0 (/ +wheel_y 2) 0) +nest_join_melt 4)
			(nest-part +nest_kind_box +vox_mat_walnut '(16 3 7) (list 0 (- 3 (/ +wheel_y 2)) 0) +nest_join_melt 6 :nil 1)) :thing)
		;what they are thrown through
		(list (nest-shape (nest-part +nest_kind_ring +vox_mat_gold '(14 1.8) '(0 0 0) :nil :nil (quat-axis-angle (doubles +double_0 +double_0 +double_1) (/ +double_pi +double_2)))) :thing)
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_satin_white (list +block +block +block) '(0 0 0) :nil :nil :nil 0.6)) :thing)
		(list (nest-shape (nest-part +nest_kind_box +vox_mat_satin_green (list +block +block +block) '(0 0 0) :nil :nil :nil 0.6)
			(nest-part +nest_kind_ball +vox_mat_gold '(4.5) '(0 0 9.5) +nest_join_cut) (nest-part +nest_kind_ball +vox_mat_gold '(4.5) '(0 0 -9.5) +nest_join_cut)) :thing))
	*works_tiles* (map (# (list (nest-shape (nest-part +nest_kind_box %0 *tile_half* '(0 0 0) :nil :nil :nil 0.5)) :tile))
		(list +vox_mat_domino_red +vox_mat_domino_copper +vox_mat_domino_gold +vox_mat_domino_jade +vox_mat_domino_blue +vox_mat_domino_plum))
	*works_shapes* (cat *works_shapes* *works_tiles*))

(defun works-at (x y z)
	; (works-at x y z) -> doubles
	;a place from the middle of the hall's floor
	(apply (const doubles) (map (const +) *works_at* (map (const n2d) (list x y z)))))

(defun works-roll (angle)
	; (works-roll angle) -> doubles
	;turned so far about the way that is deep
	(quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) angle))

(defun works-facing (way)
	; (works-facing way) -> doubles
	;turned about up so that x goes a way, flat
	(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (atan2 (neg (third way)) (first way))))

(defclass Works (tumble) (Stander tumble)
	; (Works tumble) -> works
	;all of it put among the things of a world, new
	(def this :wheel (list) :cups (list) :angle +double_0 :carried (fill (list) +wheel_cups :nil) :balls (list) :start :nil)
	(. this :pipe +works_trough +trough_mid +trough_long +trough_fall)
	(each (# (. this :pipe +works_pipe %0 +pipe_long +pipe_fall)) *pipes*)
	;the trough's end, and those the pipes turn at, a box each
	(. tumble :wall (works-at (+ (first +trough_mid) +trough_long) 12 +pipes_back) (doubles +double_4 +double_10 +double_8))
	(each (lambda ((x y left))
			(. tumble :show +works_shaft (works-at x y +pipes_back) (if left (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_pi)))
			(. tumble :wall (works-at (if left (+ x 11) (- x 11)) y +pipes_back) (doubles +double_3 +shaft_high +double_10))
			(each (# (. tumble :wall (works-at x y (+ +pipes_back %0)) (doubles +shaft_wide +shaft_high +double_2))) '(-8 8)))
		*shafts*)
	(each (lambda (x)
			(each (# (. tumble :show +works_post (works-at x +post_high (+ +pipes_back %0)))
				(. tumble :wall (works-at x +post_high (+ +pipes_back %0)) (doubles +double_2 (n2d +post_high) +double_2))) (list (neg +post_out) +post_out)))
		*posts*)
	(def this :wheel (map (# (. tumble :show +works_wheel (works-at +wheel_x +wheel_y (+ +pipes_back %0)))) (list (neg +wheel_side) +wheel_side))
		:cups (map (lambda (_) (. tumble :show +works_cup (works-at 0 0 +pipes_back))) (get :carried this)))
	(each (# (. tumble :show +works_stand (works-at +wheel_x (/ +wheel_y 2) (+ +pipes_back %0)))
		(. tumble :wall (works-at +wheel_x (/ +wheel_y 2) (+ +pipes_back %0)) (doubles +double_6 (n2d (/ +wheel_y 2)) +double_4))) (list (- 0 +wheel_side 9) (+ +wheel_side 9)))
	(. tumble :show +works_hoop (works-at 35 191 +pipes_back))
	;the balls, along the pipes to begin with
	(times +marbles
		(push (get :balls this) (. tumble :put (if (= (% (!) 3) 0) +works_steel +works_marble) (. this :ball_home (!)) :nil :nil :t)))
	(. this :curl)
	(. this :blocks)

	(defmethod :ball_home (i)
		; (. works :ball_home i) -> doubles
		;where one of the balls is to begin with, over a pipe
		(bind '(x y down) (elem-get *pipes* (% i 4)))
		(works-at (+ x -60 (* 30 (/ i 4))) (+ y 17) +pipes_back))

	(defmethod :bring_back ()
		; (. works :bring_back)
		;a ball knocked out of the hall and off the edge put where it began, at rest
		(each (lambda (ball)
				(when (< (second (elem-get ball +tumbled_at)) +double_0)
					(stand-put (elem-get ball +tumbled_at) (. this :ball_home (!)))
					(stand-put (. (get :tumble this) :vel ball) (const (doubles +double_0 +double_0 +double_0)))))
			(get :balls this)))

	(defmethod :pipe (which (x y down) long fall)
		; (. works :pipe which (x y down) long fall)
		;a pipe, or the trough, its floor and its two sides boxes
		(defq tumble (get :tumble this) turn (works-roll (if down (neg (atan (n2d fall))) (atan (n2d fall)))) at (works-at x y +pipes_back) length_of (n2d long)
			box_at (lambda (up out) (nums-add at (quat-vec3-rot turn (doubles +double_0 (n2d up) (n2d out))))))
		(. tumble :show which at turn)
		(. tumble :wall (box_at +pipe_floor 0) (doubles length_of +double_2 +double_8) turn)
		(each (# (. tumble :wall (box_at (+ +pipe_deep 1) %0) (doubles length_of +double_6 +double_2) turn)) '(-7 7)))

	(defmethod :curl ()
		; (. works :curl)
		;the dominoes, each so far along from the last, and the ball that starts them
		(defq tumble (get :tumble this) round +double_0 at :nil things (list)
			place (lambda (a) (defq out (+ +curl_out (* (- +curl_in +curl_out) (/ a +curl_round))) b (+ a +curl_from))
				(nums-add (works-at +curl_x (second *tile_half*) +curl_z) (doubles (* out (cos b)) +double_0 (* out (sin b))))))
		(while (< round +curl_round)
			(defq at (place round) way (vec-norm (nums-sub (place (+ round (const (n2d 0.01)))) at)))
			(if (empty? things)
				(def this :start (. tumble :put +works_steel (nums-sub (nums-sub at (nums-scale way +start_back)) (doubles +double_0 (n2d (- (second *tile_half*) 5)) +double_0)) :nil :nil :t) :start_way way))
			(push things (. tumble :put (+ +works_tile_first (% (/ (length things) 6) (- +works_tile_last +works_tile_first -1))) at (works-facing way) :nil :t))
			(setq round (+ round (/ +curl_apart (+ +curl_out (* (- +curl_in +curl_out) (/ round +curl_round)))))))
		(. this :set_of (push things (get :start this))))

	(defmethod :blocks ()
		; (. works :blocks)
		;the wall of them, a row on a row, one less each time
		(defq things (list) tumble (get :tumble this))
		(times +wall_row
			(defq row (!) many (- +wall_row row))
			(times many
				(push things (. tumble :put (if (= (% (+ (!) row) 2) 0) +works_block +works_block_dark)
					(nums-add (works-at +wall_x (+ +block (* 2 +block row)) +wall_z) (doubles (* (/ (n2d (- (* 2 (!)) many -1)) +double_2) +block_apart) +double_0 +double_0)) :nil :nil :t))))
		(. this :set_of things))

	(defmethod :cup_at (i)
		; (. works :cup_at i) -> (angle at)
		;how far round from the bottom a cup is, 0 to once round, and where
		(defq a (angle-round (+ (get :angle this) (* (n2d i) (const (/ +double_2pi (n2d +wheel_cups)))))))
		(list a (nums-add (works-at +wheel_x +wheel_y +pipes_back) (nums-scale (doubles (sin a) (neg (cos a)) +double_0) (const (n2d +wheel_big))))))

	(defmethod :lift (dt)
		; (. works :lift dt)
		;the wheel on, its cups upright, each with the ball it has, that it took
		;at the bottom and throws once it is over the top
		(defq tumble (get :tumble this) carried (get :carried this) ease_by (max +double_0 (- +double_1 (* dt +cup_settle))))
		(def this :angle (+ (get :angle this) (* dt +wheel_speed)))
		(each (# (stand-turn (elem-get %0 +tumbled_spin) (works-roll (get :angle this)))) (get :wheel this))
		(each (lambda (cup ride)
				(bind '(a at) (. this :cup_at (!)))
				(stand-put (elem-get cup +tumbled_at) at)
				(cond
					(ride
						(bind '(ball off) ride)
						(nums-scale off ease_by off)
						(stand-put (elem-get ball +tumbled_at) (nums-add at off))
						(when (> a (const (+ +double_pi +cup_throw)))
							(elem-set carried (!) :nil)
							(. tumble :hold ball :nil)
							(defq way (nums-sub (works-at (first *throw_to*) (second *throw_to*) +pipes_back) (elem-get ball +tumbled_at)))
							(stand-put (. tumble :vel ball) (nums-add (nums-scale way (const (/ +double_1 +throw_time))) (nums-scale *tumble_falls* (const (/ +throw_time (n2d -2))))))))
					((< a +cup_near)
						(when (defq ball (some (# (and (/= (elem-get %0 +tumbled_quiet) +tumble_held) (< (vec-dist (elem-get %0 +tumbled_at) at) +cup_reach) %0)) (get :balls this)))
							(. tumble :hold ball :t)
							(elem-set carried (!) (list ball (nums-sub (elem-get ball +tumbled_at) at)))))))
			(get :cups this) carried))

	(defmethod :step (dt)
		; (. works :step dt) -> works
		;all that moves itself on by dt, a double, before the physics is
		(when (> dt +double_0)
			(. this :lift dt)
			(. this :bring_back)
			(. this :stand_all dt)
			(enum-bind +stood (first (get :sets this)) at since)
			(when (and (= at +set_up) (> since +set_wait))
				(defq ball (get :start this))
				(elem-set (first (get :sets this)) +stood_since +double_0)
				(. (get :tumble this) :rouse ball)
				(stand-put (. (get :tumble this) :vel ball) (nums-scale (get :start_way this) +start_speed))))
		this))
