;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the works of a clock that stands in a cabinet, ./scenes.inc, all of it
; shapes of parts, lib/nest/shape.inc, that go where they are put and move
; what they meet, (. tumble :drive), ./tumble.inc. A pendulum lets a wheel
; go on half a tooth a second, and that turns two more, their teeth in each
; other's. Its hands are at the time it is.
;
; Two wheels lie on the floor and go round for good, and on the big one
; stands a ring of figures, that ride on it till they are knocked off and
; then go back. The cabinet's glass is panes that break, ./glass.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/scalar.inc")
(import "lib/date/date.inc")
(import "./castle.inc")

;the shapes of it, after those of the castle
(enums +clock +castle_shapes
	(enum great mid escape bob anchor hour_hand minute_hand stand stand_high flat flat_small figure figure_dark pane))

(defq
	;how far apart the teeth are, in what a wheel's radius is of how many it has, twice
	+tooth 4
	;the wheels that stand: how many teeth, where their middles are, half how thick,
	;and how much of one is open, but for its spokes; and how far back and out from
	;them what holds their axles is
	+great_teeth 48 +mid_teeth 28 +wheel_half 6 +wheel_open 0.78
	*great_at* '(-72 106 -96) *stands_out* '(-34 40) +mid_from (n2d 0.5) +escape_teeth 15 +escape_big 40 +escape_out 26
	;the pendulum: how high over the middle wheel it hangs and how far out, clear of
	;the axle and what holds it, how long it is, how big
	;its bob, how far to a side it goes, how long a tick takes, how hard it is, and how
	;big what ticks sounds, and tocks
	+swing_up 74 +swing_long 186 +bob_big 20 +swing_most (n2d 0.17) +tick_time (n2d 0.16) +tick_hard (n2d 90) +tick_big (n2d 5) +tock_big (n2d 9) +swing_out 58 +anchor_lean (n2d 0.6)
	;those that lie flat: teeth, half how thick, where the big one is, which way the other is
	;from it, and how fast it goes round
	+flat_teeth 52 +flat_small_teeth 30 +flat_half 6 *flat_at* '(50 8 46) +flat_from (n2d 3.4) +flat_speed (n2d 0.22)
	;the figures on it, how many and how far out, half how high one is, and how
	;much of how far it is out of its place is made good a second
	+figures 10 +figure_out (n2d 74) +figure_high 13 +figure_keep +double_4
	;the dial's middle, how high, and how deep its hands are, one before the other
	+dial_up 184 +hands_back -184 +hands_apart -5
	;the glass: how far out it is, half how thick, where a pane is cut across and
	;up as it breaks, from its one edge to its other, the middle of the first of
	;each side's two lights, and of the two rows of them
	+panes_out 176 *panes_across* (map (const n2d) '(-79.9 -31 22 79.9)) *panes_cut* (map (const n2d) '(-83.9 -47 -4 36 83.9)) +light_mid 88 *lights_up* '(84 268)
	+clock_deep (quat-axis-angle (doubles +double_1 +double_0 +double_0) (/ +double_pi +double_2))
	;and how many seconds its hands may be out before they are put right
	+half_day (n2d (* 12 3600)) +an_hour (n2d 3600) +a_minute (n2d 60) +clock_out +double_2)

(defun clock-wheel (teeth half open stuff spokes &rest more)
	; (clock-wheel num num num mat mat part ...) -> shape
	;a wheel with spokes, that lies flat
	(defq big (/ (* teeth +tooth) 2) long (* (n2d big) (n2d open)))
	(apply (const nest-shape) (cat (list (nest-part +nest_kind_gear stuff (list big half teeth))
			(nest-part +nest_kind_rod stuff (list long (* 2 half)) '(0 0 0) +nest_join_cut))
		(map (# (nest-part +nest_kind_box spokes (list (+ long +double_1) (/ half 2) 3.5) '(0 0 0) :nil :nil (quat-axis-angle (doubles +double_0 +double_1 +double_0) (/ (* (n2d %0) +double_pi) +double_3)) 0.5)) '(0 1 2))
		(list (nest-part +nest_kind_rod spokes (list 11 (+ half 3)) '(0 0 0) +nest_join_melt 2)) more)))

(defun clock-figure (coat hat)
	; (clock-figure mat mat) -> shape
	;a soldier of wood on a round foot
	(nest-shape (nest-part +nest_kind_rod +vox_mat_brass '(7 1) (list 0 (- 1 +figure_high) 0))
		(nest-part +nest_kind_rod +vox_mat_satin_white '(3.4 4) (list 0 (- 6 +figure_high) 0))
		(nest-part +nest_kind_cone coat '(5 4.5 3.8) '(0 0.5 0) :nil :nil :nil 0.4)
		(nest-part +nest_kind_rod +vox_mat_gold '(4.9 0.7) '(0 -1.5 0))
		(nest-part +nest_kind_ball +vox_mat_satin_cream '(3.4) '(0 7 0))
		(nest-part +nest_kind_rod hat '(3.3 2.6) '(0 10 0) :nil :nil :nil 0.4)
		(nest-part +nest_kind_ellipsoid coat '(1.6 4 1.6) '(0 2 5.2))
		(nest-part +nest_kind_ellipsoid coat '(1.6 4 1.6) '(0 2 -5.2))))

(defun clock-stand (high)
	; (clock-stand num) -> shape
	;what holds an end of a wheel's axle so high up, on the floor
	(nest-shape (nest-part +nest_kind_cone +vox_mat_walnut (list 9 (/ high 2) 4)) (nest-part +nest_kind_ball +vox_mat_brass '(9) (list 0 (/ high 2) 0) +nest_join_melt 4)
		(nest-part +nest_kind_box +vox_mat_walnut '(18 4 8) (list 0 (- 4 (/ high 2)) 0) +nest_join_melt 6 :nil 1)))

(defq +mid_out (/ (* +tooth (+ +great_teeth +mid_teeth)) 2)
	;the middle of the middle wheel, x up and deep
	*mid_at* (list (n2i (+ (n2d (first *great_at*)) (* (n2d +mid_out) (cos +mid_from)))) (n2i (+ (n2d (second *great_at*)) (* (n2d +mid_out) (sin +mid_from)))) (third *great_at*)))

(defq *clock_shapes* (list
	(list (clock-wheel +great_teeth +wheel_half +wheel_open +vox_mat_brass +vox_mat_brass (nest-part +nest_kind_rod +vox_mat_chrome '(5 44))) :thing)
	(list (clock-wheel +mid_teeth +wheel_half 0.7 +vox_mat_copper +vox_mat_copper (nest-part +nest_kind_rod +vox_mat_chrome '(4 42) '(0 2 0))) :thing)
	(list (nest-shape (nest-part +nest_kind_gear +vox_mat_gold (list +escape_big 3 +escape_teeth)) (nest-part +nest_kind_rod +vox_mat_gold (list 26 9) '(0 0 0) +nest_join_cut)
		(nest-part +nest_kind_box +vox_mat_gold '(28 2 2.5)) (nest-part +nest_kind_box +vox_mat_gold '(2.5 2 28)) (nest-part +nest_kind_rod +vox_mat_gold '(8 5))) :thing)
	;the pendulum, about where it hangs
	(list (nest-shape (nest-part +nest_kind_rod +vox_mat_walnut (list 2.5 (/ +swing_long 2)) (list 0 (/ +swing_long -2) 0))
		(nest-part +nest_kind_ellipsoid +vox_mat_brass (list +bob_big +bob_big 6) (list 0 (neg +swing_long) 0))
		(nest-part +nest_kind_rod +vox_mat_chrome '(4 19) '(0 0 -13) :nil :nil +clock_deep)) :thing)
	;what lets the wheel go, two arms and their pallets
	(list (nest-shape (nest-part +nest_kind_box +vox_mat_chrome '(16 2.5 2.5) '(-14 -9 0) :nil :nil (quat-axis-angle (doubles +double_0 +double_0 +double_1) +anchor_lean))
		(nest-part +nest_kind_box +vox_mat_chrome '(16 2.5 2.5) '(14 -9 0) :nil :nil (quat-axis-angle (doubles +double_0 +double_0 +double_1) (neg +anchor_lean)))
		(nest-part +nest_kind_box +vox_mat_ruby '(2 6 3) '(-26 -22 0)) (nest-part +nest_kind_box +vox_mat_ruby '(2 6 3) '(26 -22 0))
		(nest-part +nest_kind_rod +vox_mat_chrome '(6 4) '(0 0 0) :nil :nil +clock_deep)) :thing)
	;the hands, that point up as they are made
	(list (nest-shape (nest-part +nest_kind_box +vox_mat_lacquer '(3.5 26 1) '(0 22 0)) (nest-part +nest_kind_ball +vox_mat_lacquer '(8) '(0 48 0))
		(nest-part +nest_kind_box +vox_mat_lacquer '(20 80 1) '(0 48 0) +nest_join_both) (nest-part +nest_kind_cone +vox_mat_lacquer '(3 9 0.4) '(0 63 0))
		(nest-part +nest_kind_rod +vox_mat_gold '(9 1.6) '(0 0 0) :nil :nil +clock_deep)) :thing)
	(list (nest-shape (nest-part +nest_kind_box +vox_mat_lacquer '(2.5 46 1) '(0 42 0)) (nest-part +nest_kind_cone +vox_mat_lacquer '(4.5 14 0.4) '(0 98 0))
		(nest-part +nest_kind_box +vox_mat_lacquer '(4 9 1) '(0 -15 0)) (nest-part +nest_kind_rod +vox_mat_gold '(7 2.4) '(0 0 0) :nil :nil +clock_deep)) :thing)
	(list (clock-stand (second *great_at*)) :thing)
	(list (clock-stand (second *mid_at*)) :thing)
	;those that lie on the floor, of brass round a plate
	(list (nest-shape (nest-part +nest_kind_gear +vox_mat_brass (list (/ (* +flat_teeth +tooth) 2) +flat_half +flat_teeth)) (nest-part +nest_kind_rod +vox_mat_satin_green '(92 6.4))
		(nest-part +nest_kind_rod +vox_mat_satin_cream '(56 6.7)) (nest-part +nest_kind_rod +vox_mat_brass '(20 7)) (nest-part +nest_kind_ellipsoid +vox_mat_brass '(12 10 12) '(0 6 0))) :thing)
	(list (nest-shape (nest-part +nest_kind_gear +vox_mat_copper (list (/ (* +flat_small_teeth +tooth) 2) +flat_half +flat_small_teeth)) (nest-part +nest_kind_rod +vox_mat_walnut '(48 6.4))
		(nest-part +nest_kind_rod +vox_mat_copper '(14 7)) (nest-part +nest_kind_ellipsoid +vox_mat_copper '(9 8 9) '(0 6 0))) :thing)
	(list (clock-figure +vox_mat_domino_red +vox_mat_lacquer) :thing)
	(list (clock-figure +vox_mat_domino_blue +vox_mat_lacquer) :thing)
)
	*clock_kit* (glass-kit (list +vox_mat_pane) +double_1 *panes_across* *panes_cut*)
	*clock_shapes* (cat *clock_shapes* (map (# (list %0 :thing)) (second *clock_kit*))))

(defun clock-at (x y z)
	; (clock-at x y z) -> doubles
	;a place from the middle of the floor
	(doubles (n2d x) (n2d y) (n2d z)))

(defun clock-now ()
	; (clock-now) -> seconds
	;the time of day
	(bind '(second minute hour &ignore) (date))
	(+ (n2d second) (* (n2d minute) +a_minute) (* (n2d hour) +an_hour)))

(defun clock-mesh (angle teeth other_teeth from)
	; (clock-mesh angle num num angle) -> angle
	;how far a wheel is turned whose teeth are in those of one turned by angle, from
	;the way from that to it, both as they go round from x
	(+ from +double_pi (* (/ +double_2pi (n2d other_teeth)) (- +double_1/2 (/ (* (- angle from) (n2d teeth)) +double_2pi)))))

(defun clock-tick (time)
	; (clock-tick seconds) -> num
	;how many ticks there have been, the last as far as it has got: one as the
	;pendulum goes through the middle
	(defq from (+ time +double_1/2) whole (floor from))
	(+ whole (ease-unit (min +double_1 (/ (- from whole) +tick_time)))))

(defun clock-boxes (shape)
	; (clock-boxes shape) -> ((half turn at) ...)
	;the box of each part that is put to a shape
	(filter (const identity) (map (lambda (part)
			(defq join (n2i (elem-get part +nest_part_join)))
			(when (or (= join +nest_join_add) (= join +nest_join_melt))
				(list (nest-part-half part) (slice part +nest_part_turn_w +nest_part_size_x) (slice part +nest_part_x +nest_part_round))))
		(partition (nums-convert (slice shape +nest_shape_size -1) (doubles)) +nest_part_size))))

(defclass Clock (tumble &optional time) (Stander tumble)
	; (Clock tumble [seconds]) -> clock
	;all of it put among the things of a world, new, at a time of day, or at what
	;it is now, and kept to that, if not said
	(def this :time (ifn time (clock-now)) :now (not time) :gone +double_0 :flat +double_0 :moved (list))
	(defq wheel (lambda (which at teeth half inner turn &optional big)
			(. tumble :drive which at (nest-gear-boxes (n2d (ifn big (/ (* teeth +tooth) 2))) (n2d half) teeth (n2d inner)) turn))
		hung (lambda (which at) (. tumble :drive which at (clock-boxes (first (elem-get (get :kinds tumble) which)))))
		mid (apply (const clock-at) *mid_at*) out (doubles +double_0 +double_0 (n2d +escape_out)) up (doubles +double_0 (n2d +swing_up) +double_0))
	(def this :great (wheel +clock_great (apply (const clock-at) *great_at*) +great_teeth +wheel_half (/ (* +great_teeth 3) 2) +clock_deep)
		:mid (wheel +clock_mid mid +mid_teeth +wheel_half (/ (* +mid_teeth 7) 5) +clock_deep)
		:escape (wheel +clock_escape (nums-add mid out) +escape_teeth 3 26 +clock_deep +escape_big)
		:anchor (hung +clock_anchor (nums-add mid (nums-add out up)))
		:bob (hung +clock_bob (nums-add mid (nums-add up (doubles +double_0 +double_0 (n2d +swing_out)))))
		:hour (hung +clock_hour_hand (clock-at 0 +dial_up +hands_back)) :minute (hung +clock_minute_hand (clock-at 0 +dial_up (+ +hands_back +hands_apart)))
		:big (wheel +clock_flat (apply (const clock-at) *flat_at*) +flat_teeth +flat_half 0 :nil)
		:small (wheel +clock_flat_small (nums-add (apply (const clock-at) *flat_at*)
			(nums-scale (doubles (cos +flat_from) +double_0 (neg (sin +flat_from))) (n2d (/ (* +tooth (+ +flat_teeth +flat_small_teeth)) 2)))) +flat_small_teeth +flat_half 0 :nil))
	(each (lambda ((which (x y z)))
			(each (lambda (deep)
					(. tumble :show which (clock-at x (/ y 2) (+ z deep)))
					(. tumble :wall (clock-at x (/ y 2) (+ z deep)) (doubles +double_8 (n2d (/ y 2)) +double_6)))
				*stands_out*))
		(list (list +clock_stand *great_at*) (list +clock_stand_high *mid_at*)))
	(. this :ring)
	(. this :glass)
	(. this :turn_all +double_0)

	(defmethod :ring ()
		; (. clock :ring)
		;the figures on the big wheel
		(defq tumble (get :tumble this) things (list))
		(times +figures
			(bind '(at turn) (. this :figure_home (!)))
			(push things (. tumble :put (if (= (% (!) 2) 0) +clock_figure +clock_figure_dark) at turn :nil :t)))
		(. this :set_of things)
		(each (# (. tumble :rouse %0)) things))

	(defmethod :glass ()
		; (. clock :glass)
		;the panes of its back and its two sides, four to each
		(defq d (. (get :tumble this) :glaze *clock_kit* +clock_pane) aside (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (const (/ +double_pi +double_2))))
		(each (lambda ((x z turn))
				(times 4
					(defq along (if (= (% (!) 2) 0) (neg +light_mid) +light_mid) up (elem-get *lights_up* (/ (!) 2)))
					(. this :pane_of d +clock_pane (if (= x 0) (clock-at along up z) (clock-at x up along)) turn)))
			(list (list 0 +panes_out (quat-unity)) (list +panes_out 0 aside) (list (neg +panes_out) 0 aside))))

	(defmethod :figure_home (i)
		; (. clock :figure_home i) -> (at turn)
		;where one of them is to be as the wheel is now, facing the way it goes
		(defq a (+ (get :flat this) (* (n2d i) (const (/ +double_2pi (n2d +figures))))))
		(list (nums-add (clock-at (first *flat_at*) (+ (second *flat_at*) +flat_half +figure_high) (third *flat_at*)) (doubles (* +figure_out (cos a)) +double_0 (* +figure_out (neg (sin a)))))
			(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (+ a (const (/ +double_pi +double_2))))))

	(defmethod :turned (thing angle deep dt &optional lies)
		; (. clock :turned thing angle :t | :nil dt [turn])
		;one put so far round, about what is deep or up, and how fast that is, for what it
		;meets; lies is how it is turned to begin with, a wheel's that stands
		(defq spin (elem-get thing +tumbled_spin) was (ifn (elem-get thing +tumbled_angle) angle) axis (if deep +whirl_z +whirl_y)
			speed (if (> dt +double_0) (/ (- angle was) dt) +double_0) turn (quat-axis-angle (if deep (const (doubles +double_0 +double_0 +double_1)) (const (doubles +double_0 +double_1 +double_0))) was))
		(if lies (setq turn (quat-mul turn lies)))
		(elem-set thing +tumbled_angle angle)
		(elem-set spin axis speed)
		(stand-turn spin turn)
		(if (/= speed +double_0) (push (get :moved this) (list thing (cond (lies) (deep turn))))))

	(defmethod :turn_all (dt)
		; (. clock :turn_all dt)
		;every wheel and hand of it as it is at its time
		(defq time (get :time this) ticks (clock-tick (get :gone this)) escape (* ticks (const (/ +double_pi (n2d +escape_teeth))))
			great (clock-mesh escape +mid_teeth +great_teeth (const (+ +mid_from +double_pi))) flat (get :flat this)
			swing (* +swing_most (cos (* (get :gone this) +double_pi))))
		(clear (get :moved this))
		(. this :turned (get :escape this) escape :t dt +clock_deep)
		(. this :turned (get :mid this) escape :t dt +clock_deep)
		(. this :turned (get :great this) great :t dt +clock_deep)
		(. this :turned (get :bob this) swing :t dt)
		(. this :turned (get :anchor this) swing :t dt)
		(. this :turned (get :hour this) (neg (* (/ time +half_day) +double_2pi)) :t dt)
		(. this :turned (get :minute this) (neg (* (/ time +an_hour) +double_2pi)) :t dt)
		(. this :turned (get :big this) flat :nil dt)
		(. this :turned (get :small this) (clock-mesh flat +flat_teeth +flat_small_teeth +flat_from) :nil dt))

	(defmethod :tick (dt)
		; (. clock :tick dt)
		;is it one more tick on in dt: heard at the wheel the pendulum lets go on
		(defq was (get :gone this) ticks (floor (+ was dt +double_1/2)))
		(if (> ticks (floor (+ was +double_1/2))) (. (get :tumble this) :sound +tick_hard (elem-get (get :escape this) +tumbled_at) :wood
			(if (even? (n2i ticks)) +tick_big +tock_big))))

	(defmethod :wake_on ()
		; (. clock :wake_on)
		;what sleeps by a wheel that moves is woken, as it would go through it. The box
		;round a wheel is as it is at any turn of it, those that swing are turned with theirs
		(defq tumble (get :tumble this) physics (get :physics tumble))
		(each (lambda ((thing turn))
				(bind '(mid half) (nest-shape-box (first (elem-get (get :kinds tumble) (elem-get thing +tumbled_which)))))
				(each (lambda ((other &ignore))
						(if (. physics :asleep? other) (. tumble :rouse (. physics :info other))))
					(. physics :within (cat '(:box) (map (const identity) half))
						(nums-add (elem-get thing +tumbled_at) (if turn (quat-vec3-rot turn mid) mid)) +tumble_loose :nil turn)))
			(get :moved this)))

	(defmethod :ride (dt)
		; (. clock :ride dt)
		;the figures' places go round with the wheel, and those that stand are kept at
		;them, or are back there while others are on their way
		(defq set (first (get :sets this)) tumble (get :tumble this) k (min +double_1 (* dt +figure_keep)) at_now (elem-get set +stood_at))
		(enum-bind +stood set things homes)
		(each (lambda (thing home)
				(bind '(at turn) (. this :figure_home (!)))
				(stand-put (first home) at)
				(stand-put (second home) turn)
				(when (or (= at_now +set_up) (and (= at_now +set_rising) (/= (elem-get thing +tumbled_quiet) +tumble_held)))
					(if (. tumble :resting? thing) (. tumble :rouse thing))
					(defq here (elem-get thing +tumbled_at) more (nums-scale (nums-sub at here) k))
					(elem-set more 1 +double_0)
					(nums-add here more here)))
			things homes))

	(defmethod :put_right (now)
		; (. clock :put_right seconds)
		;its hands put to the time if they are out, as after it was held a while, at
		;once, so nothing is hit by them
		(when (> (abs (- now (get :time this))) +clock_out)
			(def this :time now)
			(each (# (elem-set (get %0 this) +tumbled_angle :nil)) '(:hour :minute))))

	(defmethod :step (dt)
		; (. clock :step dt) -> clock
		;all that moves itself on by dt, a double, before the physics is
		(when (> dt +double_0)
			(def this :time (+ (get :time this) dt))
			(. this :tick dt)
			(if (get :now this) (. this :put_right (clock-now)))
			(def this :gone (+ (get :gone this) dt) :flat (+ (get :flat this) (* dt +flat_speed)))
			(. this :turn_all dt)
			(. this :wake_on)
			(. this :ride dt)
			(. this :stand_all dt))
		this))
