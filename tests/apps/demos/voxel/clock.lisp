;assures apps/demos/voxel/clock
(report-header "Voxel's clock: its hands at the time, its wheels in each other's teeth, and its glass")
(import "apps/demos/voxel/clock.inc")
(import "./set_kit.inc")

(defun vk-turned (key)
	; (vk-turned key) -> double
	;how far round one of it is
	(elem-get (get key vk_clock) +tumbled_angle))
(defun vk-near? (a b)
	; (vk-near? angle angle) -> :t | :nil
	(< (abs (- a b)) (const (n2d 0.001))))

;at ten past ten, in minutes
(defq +vk_now (n2d 610) +vk_hour (n2d 60) +vk_half_day (n2d 720) vk_tumble (sk-tumble (cat *works_shapes* *castle_shapes* *clock_shapes*)) vk_clock (Clock vk_tumble (* +vk_now +a_minute)))
(def vk_clock :down_for +double_4)
(assert-true "the hands are where ten past ten has them" (and (vk-near? (vk-turned :hour) (* +double_2pi (/ +vk_now +vk_half_day)))
	(vk-near? (* +double_2pi (- (/ +vk_now +vk_hour) +double_10)) (- (vk-turned :minute) (* +double_2pi +double_10)))))
;who faces the dial looks along z, so x is to their left
(assert-list-eq "seen from before the dial, one is up to the left and one up to the right" '((:t :t) (:nil :t))
	(map (# (map! (# (if (> %0 +double_0) :t)) (list (quat-vec3-rot (quat-axis-angle (doubles +double_0 +double_0 +double_1) (vk-turned %0)) (doubles +double_0 +double_1 +double_0))) 0 2)) '(:hour :minute)))
(assert-true "a tooth of one wheel is a tooth of the next, the other way" (vk-near? (neg (/ +double_2pi (const (n2d +flat_small_teeth))))
	(- (clock-mesh (/ +double_2pi (const (n2d +flat_teeth))) +flat_teeth +flat_small_teeth +double_1) (clock-mesh +double_0 +flat_teeth +flat_small_teeth +double_1))))
(assert-true "the pendulum lets it go on a tick a second" (vk-near? (- (clock-tick +double_5) (clock-tick +double_1)) +double_4))
;what it swings by, the middle wheel, its axle and what holds that, and the wheel
;it lets go, is all behind its arm and its bob, however far it has swung
(defq vk_shape (# (first (elem-get (get :kinds vk_tumble) %0))) vk_mid (third *mid_at*)
	vk_front (lambda (which axis) (bind '(mid half) (nest-shape-box (vk_shape which))) (+ (elem-get mid axis) (elem-get half axis)))
	vk_back (reduce! (lambda (least (half & at)) (min least (- (third at) (third half)))) (list (clock-boxes (vk_shape +clock_bob))) +double_0 0 2))
(assert-true "the pendulum swings clear of what is behind it" (> (+ vk_back (third (elem-get (get :bob vk_clock) +tumbled_at)))
	(+ (n2d vk_mid) (max (vk_front +clock_mid 1) (+ (vk_front +clock_escape 1) (n2d +escape_out)) (+ (vk_front +clock_stand_high 2) (n2d (last *stands_out*)))))))
(defq vk_escape (vk-turned :escape) vk_flat (get :flat vk_clock) vk_ring (first (get :sets vk_clock)))
(sk-on vk_clock vk_tumble 240)
(assert-true "in four seconds that wheel is four ticks on" (vk-near? (* +double_4 (/ +double_pi (n2d +escape_teeth))) (- (vk-turned :escape) vk_escape)))
(assert-true "and the figures have ridden round on theirs, all of them stood" (and (> (- (get :flat vk_clock) vk_flat) +double_1/2) (= (sk-out vk_ring) 0) (= (elem-get vk_ring +stood_at) +set_up)))
(defq vk_panes (rest (get :sets vk_clock)) vk_up? (# (= (elem-get %0 +stood_at) +set_up)))
(assert-list-eq "twelve lights, a pane in each" '(12 :t) (list (length vk_panes) (every vk_up? vk_panes)))
;through the lower light at the back, from in the cabinet
(. vk_tumble :fire +works_steel (clock-at (neg +light_mid) 60 100) (sk-at 0 0 480))
(sk-on vk_clock vk_tumble 20)
(assert-true "a pane that is hit is in pieces, and no other is" (and (> (length (. vk_tumble :pieces)) 1) (not (vk_up? (first vk_panes))) (some! vk_up? (list vk_panes) :t 1 -1)))
(assert-list-eq "it comes down, and goes back up" '(:t :t) (sk-back? vk_clock vk_tumble 1 1500))

;one at no time said is kept to the time it is, though it was held a while
(defq vk_clock (Clock (sk-tumble (cat *works_shapes* *castle_shapes* *clock_shapes*))))
(def vk_clock :time (- (get :time vk_clock) +an_hour))
(. vk_clock :step +sk_dt)
(assert-true "held an hour, its hands are put right, and hit nothing as they are" (and (< (abs (- (get :time vk_clock) (clock-now))) +clock_out)
	(= (elem-get (elem-get (get :minute vk_clock) +tumbled_spin) +whirl_z) +double_0)))
