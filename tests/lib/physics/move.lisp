(report-header "Mover")

(import "lib/physics/move.inc")
(import "lib/consts/numbers.inc")
(defq +m_0_001 (n2d 0.001) +m_0_01 (n2d 0.01))

;places, near, and a frame step
(defq +m_dt (/ +double_1 (n2d 60))
	m_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z)))
	m_near (lambda (a b e) (< (reduce max (map (lambda (x y) (abs (- x y))) a b) +double_0) e))
	m_len (lambda (v) (sqrt (nums-dot v v))))

;a body goes on by its velocity, the app's own doubles moved
(defq m (Mover (m_at 100 100 100)) m_place (m_at 10 10 10)
	m_a (. m :add m_place (m_at 6 0 0)))
(times 60 (. m :step +m_dt))
(assert-true "on by its velocity" (m_near m_place (m_at 16 10 10) +m_0_001))
(assert-true "the app's own place" (eql m_place (. m :place m_a)))

;out of one side of the box and in at the other
(. m :set m_a :mass +double_1)
(elem-set (. m :vel m_a) 0 (const (n2d -1200)))
(. m :step +m_dt)
(assert-true "in at the other side" (> (first m_place) (const (n2d 90))))

;a kick by its mass, at once, or taken up at its rate
(defq m (Mover) m_a (. m :add (m_at 0 0 0)) m_b (. m :add (m_at 0 0 0)))
(. m :set m_a :mass +double_2)
(. m :impulse m_a (m_at 4 0 0))
(assert-true "a kick over its mass" (m_near (. m :vel m_a) (m_at 2 0 0) +m_0_001))
(. m :set m_b :take +double_4)
(. m :push m_b (m_at 4 0 0))
(assert-true "taken up, not yet" (m_near (. m :vel m_b) (m_at 0 0 0) +m_0_001))
(. m :step +m_dt)
(assert-true "taken up a share a step" (< +double_0 (first (. m :vel m_b)) +double_1))
(times 120 (. m :step +m_dt))
(assert-true "and all of it in time" (m_near (. m :vel m_b) (m_at 4 0 0) +m_0_01))

;damped by its drag, and no faster than its top
(defq m (Mover) m_a (. m :add (m_at 0 0 0) (m_at 10 0 0)) m_b (. m :add (m_at 0 0 0) (m_at 10 0 0)))
(. m :set m_a :drag +double_1)
(. m :set m_b :top +double_4)
(times 60 (. m :step +m_dt))
(assert-true "damped" (< (m_len (. m :vel m_a)) +double_4))
(assert-true "no faster than its top" (m_near (. m :vel m_b) (m_at 4 0 0) +m_0_001))

;a cruise: its drag takes down only the speed over it, the way kept
(defq m (Mover) m_a (. m :add (m_at 0 0 0) (m_at 0 10 0)) m_b (. m :add (m_at 0 0 0) (m_at 0 2 0)))
(. m :set m_a :drag +double_1 :cruise +double_3)
(. m :set m_b :drag +double_1 :cruise +double_3)
(. m :step +m_dt)
(assert-true "over it, the speed over it damped a step, c + (s - c) (1 - drag dt), to the bit"
	(= (second (. m :vel m_a)) (+ +double_3 (* +double_7 (- +double_1 +m_dt)))))
(times 600 (. m :step +m_dt))
(assert-true "down to it in time, and no further" (< +double_3 (second (. m :vel m_a)) (const (n2d 3.001))))
(assert-true "its way kept" (and (= (first (. m :vel m_a)) +double_0) (= (third (. m :vel m_a)) +double_0)))
(assert-true "under it, not damped at all" (eql (. m :vel m_b) (m_at 0 2 0)))

;a shove eased in, never a jump
(defq m (Mover) m_a (. m :add (m_at 0 0 0)))
(. m :shove m_a (m_at 3 0 0))
(. m :step +m_dt)
(assert-true "a shove, a part a step" (< +double_0 (first (. m :place m_a)) +double_1))
(times 120 (. m :step +m_dt))
(assert-true "and all of it in time" (m_near (. m :place m_a) (m_at 3 0 0) +m_0_01))
(. m :shove m_a (m_at 2 0 0) :t)
(. m :shove m_a (m_at 2 0 0) :t)
(times 120 (. m :step +m_dt))
(assert-true "a shove as now, not added up" (m_near (. m :place m_a) (m_at 5 0 0) +m_0_01))

;two meeting head on: bounced apart, the lighter the more, and shoved
;apart; going apart, no bounce
(defq m (Mover) m_a (. m :add (m_at 0 0 0) (m_at 2 0 0)) m_b (. m :add (m_at 3 0 0) (m_at -2 0 0)))
(. m :set m_b :mass +double_8)
(defq m_closing (. m :hit m_a m_b (m_at 1 0 0) +double_1 (const (n2d 1.5)) (const (n2d 1.5))))
(assert-true "closing" (< m_closing +double_0))
(assert-true "both turned back" (and (< (first (. m :vel m_a)) +double_0) (< (first (. m :vel m_b)) +double_0)))
(assert-true "the lighter turned the more"
	(> (- +double_2 (first (. m :vel m_a))) (* +double_4 (- (first (. m :vel m_b)) +double_-2))))
(times 60 (. m :step +m_dt))
(assert-true "and shoved apart" (> (- (first (. m :place m_b)) (first (. m :place m_a))) +double_3))
(assert-eq "going apart, no bounce" +double_0 (. m :hit m_a m_b (m_at 1 0 0) +double_0 +double_1 +double_1))

;a kinematic body is not moved by a kick nor a hit, but moves the other
(defq m (Mover) m_a (. m :add (m_at 0 0 0) (m_at 2 0 0)) m_b (. m :add (m_at 3 0 0)))
(. m :set m_a :kinematic :t)
(. m :impulse m_a (m_at -9 0 0))
(assert-true "a kick does not move it" (m_near (. m :vel m_a) (m_at 2 0 0) +m_0_001))
(. m :hit m_a m_b (m_at 1 0 0) +double_1 +double_1 +double_1)
(assert-true "nor a hit" (m_near (. m :vel m_a) (m_at 2 0 0) +m_0_001))
(assert-true "the other moved off it" (> (first (. m :vel m_b)) +double_2))

;one following another has its velocity, at once or eased to it
(defq m (Mover) m_a (. m :add (m_at 0 0 0) (m_at 5 0 0)) m_b (. m :add (m_at 0 0 0))
	m_c (. m :add (m_at 0 0 0)))
(. m :set m_b :follows m_a)
(. m :set m_c :follows m_a :follow_rate +double_2)
(. m :step +m_dt)
(assert-true "following, its leader's velocity" (m_near (. m :vel m_b) (m_at 5 0 0) +m_0_001))
(assert-true "eased to it" (< +double_0 (first (. m :vel m_c)) +double_1))
(. m :remove m_a)
(assert-eq "its leader gone, it follows none" -1 (elem-get (get :follows m) m_b))
(assert-eq "a number used again" m_a (. m :add (m_at 0 0 0)))

;its velocity turned to the way it faces, its speed kept
(defq m (Mover) m_a (. m :add (m_at 0 0 0) (m_at 4 0 0)))
(. m :set m_a :align (const (n2d 30)))
(. m :face m_a (m_at 0 0 1))
(times 30 (. m :step +m_dt))
(assert-true "turned to the way it faces" (> (third (. m :vel m_a)) (const (n2d 3.9))))

;a spin, no faster than its top, its turn kept of length 1
(defq m (Mover) m_spin (doubles +double_0 +double_0 +double_0 +double_1 +double_0 +double_0 +double_0)
	m_a (. m :add (m_at 0 0 0) :nil m_spin))
(. m :set m_a :spin_top +double_1)
(. m :spin m_a (m_at 0 3 0))
(assert-true "no faster than its top" (m_near (slice m_spin +whirl_rate_first +whirl_turn_first) (m_at 0 1 0) +m_0_001))
(times 60 (. m :step +m_dt))
(assert-true "turned, of length 1" (m_near (list (m_len (slice m_spin +whirl_turn_first +whirl_size))) (list +double_1) (const (n2d 0.0001))))
(assert-true "turned about its way" (> (abs (elem-get m_spin +whirl_j)) (const (n2d 0.4))))

;damped toward what it is in: a river's flow carries it along, its own or
;the mover's of where it is; a steady acceleration, gravity
(defq m (Mover) m_a (. m :add (m_at 0 0 0)) m_b (. m :add (m_at 0 0 0)) m_c (. m :add (m_at 0 0 0)))
(. m :set m_a :drag +double_2 :flow (m_at 3 0 0))
(. m :set m_b :drag +double_2)
(def m :flow_fn (lambda (p) (m_at 0 0 -2)))
(. m :set m_c :accel (m_at 0 -10 0))
(times 120 (. m :step +m_dt))
(assert-true "carried along by its flow" (m_near (. m :vel m_a) (m_at 3 0 0) +double_1/10))
(assert-true "or the mover's of where it is" (m_near (. m :vel m_b) (m_at 0 0 -2) +double_1/10))
(assert-true "falling" (m_near (. m :vel m_c) (m_at 0 -20 0) +m_0_01))

;the step in VP gives what the step in Lisp it took over gave, to the bit: a
;mover with every number a body has in use among its bodies, a flow
;function, a body kinematic and one removed, stepped 240 times, and every
;double of its places, velocities, shoves, kicks and spins, their bits each
;added into h, h 31 times over each, the count and h as the Lisp left them.
;The middle of the box and how far round it, how fast, the least rate and
;its spread, a take and a mass, a kick, a follow rate, a way faced and how
;fast, gravity, a drag, a flow and a flow function's, a top
(defq +m_mid (n2d 50) +m_spread (n2d 49) +m_fast (n2d 30) +m_rate_least +double_2 +m_rate_spread +double_8
	+m_take (n2d 5) +m_mass +double_3 +m_kick_x +double_4 +m_kick_z (n2d -2) +m_follow +double_4
	+m_face (doubles (n2d 0.6) (n2d 0.8) +double_0) +m_align +double_3
	+m_gravity (doubles +double_0 (n2d -9.8) +double_1) +m_drag (n2d 1.5)
	+m_flow (doubles +double_3 +double_0 +double_-1) +m_flow_x (n2d 0.01) +m_flow_z +double_1/2 +m_top (n2d 5))

(defun m-world ()
	; (m-world) -> mover
	(defq m (Mover (m_at 100 100 100)) r (lambda (k) (sin (n2d (* k 7919)))))
	(each! (lambda ()
			(defq i (!) id (. m :add (doubles (+ +m_mid (* +m_spread (r i))) (+ +m_mid (* +m_spread (r (+ i 1000))))
						(+ +m_mid (* +m_spread (r (+ i 2000)))))
					(doubles (* +m_fast (r (+ i 3000))) (* +m_fast (r (+ i 4000))) (* +m_fast (r (+ i 5000))))
					(if (= (% i 3) 1) (doubles (r (+ i 6000)) (r (+ i 7000)) (r (+ i 8000)) +double_1 +double_0 +double_0 +double_0))
					(doubles (r (+ i 9000)) (r (+ i 9100)) (r (+ i 9200)))))
			(. m :set id :rate (+ +m_rate_least (* +m_rate_spread (abs (r (+ i 9300))))))
			(when (= (% i 2) 0)
				(. m :set id :take +m_take :mass +m_mass)
				(. m :impulse id (doubles +m_kick_x (r i) +m_kick_z)))
			(and (= (% i 3) 0) (> i 0) (. m :set id :follows (dec i) :follow_rate (if (= (% i 9) 0) +double_0 +m_follow)))
			(when (= (% i 4) 0)
				(. m :face id +m_face)
				(. m :set id :align +m_align))
			(if (= (% i 5) 0) (. m :set id :accel +m_gravity))
			(if (= (% i 6) 0) (. m :set id :drag +m_drag :flow +m_flow))
			(if (= (% i 6) 1) (. m :set id :drag +double_2))
			(if (= (% i 7) 0) (. m :set id :top +m_top))
			(if (= i 11) (. m :set id :kinematic :t))
			(. m :spin id (doubles (r (+ i 9400)) +double_0 +double_0)))
		'() 0 60)
	(. m :remove 13)
	(def m :flow_fn (lambda (p) (doubles (* (first p) +m_flow_x) +double_0 +m_flow_z)))
	m)

(defun m-digest (m)
	; (m-digest m) -> (n h)
	(defq n 0 h 0)
	(each (lambda (key)
			(each (lambda (v) (when v (each (lambda (w) (setq n (inc n) h (+ (* h 31) w))) (push (nums) v))))
				(get key m)))
		'(:places :vels :shoves :kicks :spins))
	(list n h))

(defq m_v (m-world))
(times 240 (. m_v :step +m_dt))
;frozen of the Lisp's step when it had one, and again when the fixeds the
;world is made of were read to the nearest step, not cut
(assert-list-eq "the VP step gives the Lisp's, every double" '(860 8889079726843226959) (m-digest m_v))
(assert-true "and they went somewhere" (nql (. m_v :place 0) (. (m-world) :place 0)))
(assert-error "a part of a body not a doubles" (progn (. m_v :set 2 :accel (list 1 2 3)) (. m_v :step +m_dt))
	{(move-step dt wrap places vels shoves kicks spins faces accels flows drags tops cruises rates takes aligns follow_rates follows kin live settles lifts)})

;one that is settling, slower than it is said to be, is held up by its shove as far as it
;falls, and no higher; not one that is quicker, nor its own way up, nor off what is fixed,
;(:lift), as far as that, that once
(defun m-settle (vel shove lift settle)
	; (m-settle num num num num) -> (num num)
	;how far up it goes in a step, and what of its shove is left, thousandths
	(defq m (Mover) id (. m :add (m_at 0 0 0) (m_at 0 vel 0) :nil (m_at 0 shove 0)))
	(. m :set id :settle (n2d settle) :rate (/ +double_1 +m_dt) :lift (n2d lift))
	(. m :step +m_dt)
	(map (# (n2i (floor (+ (* (second %0) (const (n2d 1000))) +double_1/2)))) (list (. m :place id) (elem-get (get :shoves m) id))))
(assert-list-eq "one that never settles goes up by all its shove" '(1000 0) (m-settle 0 1 0 0))
(assert-list-eq "one at rest not at all, and it is not owed it still" '(0 0) (m-settle 0 1 0 2))
(assert-list-eq "one that falls is held where it was" '(0 0) (m-settle -1.2 1 0 2))
(assert-list-eq "and by no more than its shove" '(-10 0) (m-settle -1.2 0.01 0 2))
(assert-list-eq "one on its way up goes on up" '(20 0) (m-settle 1.2 0 0 2))
(assert-list-eq "one that is quick has all its shove" '(950 0) (m-settle -3 1 0 2))
(assert-list-eq "one in what is fixed comes up out of that" '(500 0) (m-settle 0 1 0.5 2))
(assert-list-eq "and is put down as it was" '(-1000 0) (m-settle 0 -1 0 2))

;the pulls of a step, all in one go, in VP: each pair pulled as the same
;sums in Lisp have it, to the bit; no further than the reach; round the
;box; a pair of two that both pull the once; a kick if a body takes one
;up; one the app moves not pulled
(defq +tm_tiny (/ +double_1 (n2d 1000000)) +tm_box (n2d 100))
(defun tm-pull (m a b stands reach soft k)
	;the pull of one pair, as (. mover :attract) is to do it
	(defq wrap (get :wrap m) d (nums-sub (. m :place b) (. m :place a)))
	(if wrap (each! (lambda (w v) (if (> w +double_0)
		(elem-set d (!) (- v (* w (floor (+ (/ v w) +double_1/2))))))) (list wrap d)))
	(defq d2 (nums-dot d d))
	(when (and (< d2 (* reach reach))
			(nand (= (elem-get (get :pulls_back m) a) 1) (= (elem-get (get :pulls_back m) b) 1) (< b a)))
		(defq by (/ (* k (n2d stands)) (* (+ d2 soft) (sqrt (+ d2 +tm_tiny)))))
		(. m :push a d (* by (elem-get (get :pull m) b)))
		(. m :push b d (neg (* by (elem-get (get :pull m) a))))))
(defun tm-world ()
	(defq m (Mover (doubles +tm_box +tm_box +tm_box)))
	(each (lambda ((x y z pull both))
			(. m :set (. m :add (doubles (n2d x) (n2d y) (n2d z))) :pull (n2d pull) :pulls_back both))
		'((10 10 10 27 :t) (14.5 11 9 8 :nil) (97 10 12 64 :t) (40 40 40 1 :nil) (12 13 10 3.5 :nil) (11 10 10 5 :nil)))
	(. m :set 4 :take +double_2)
	(. m :set 5 :kinematic :t)
	m)
(defq tm_a (tm-world) tm_b (tm-world) tm_pairs (nums 0 1 1  0 2 3  2 0 3  0 3 1  0 4 2  0 5 1  2 1 12)
	tm_reach (const (n2d 20)) tm_soft +double_4 tm_k +double_1/20)
(. tm_a :attract tm_pairs tm_reach tm_soft tm_k)
(each (lambda ((a b stands)) (tm-pull tm_b a b stands tm_reach tm_soft tm_k)) (partition tm_pairs 3))
(assert-true "each pulled as the sums in Lisp have it, to the bit"
	(and (eql (str (get :vels tm_a)) (str (get :vels tm_b))) (eql (str (get :kicks tm_a)) (str (get :kicks tm_b)))))
(assert-true "two near pulled toward each other" (and (> (first (. tm_a :vel 0)) +double_0) (< (first (. tm_a :vel 1)) +double_0)))
(assert-true "round the box, the nearer way" (> (first (. tm_a :vel 2)) +double_0))
(assert-true "one past the reach not pulled" (eql (str (. tm_a :vel 3)) (str (doubles +double_0 +double_0 +double_0))))
(assert-true "one that takes a kick up kicked, its velocity as it was"
	(and (eql (str (. tm_a :vel 4)) (str (doubles +double_0 +double_0 +double_0)))
		(< (first (elem-get (get :kicks tm_a) 4)) +double_0)))
(assert-true "one the app moves not pulled" (eql (str (. tm_a :vel 5)) (str (doubles +double_0 +double_0 +double_0))))
(assert-error "pairs not in threes" (. tm_a :attract (nums 0 1) tm_reach tm_soft tm_k)
	{(move-attract pairs places vels kicks takes kin pulls both wrap reach soft k)})
(assert-error "a body there is not" (. tm_a :attract (nums 0 99 1) tm_reach tm_soft tm_k)
	{(move-attract pairs places vels kicks takes kin pulls both wrap reach soft k)})

;a hit is all in VP, move-hit: what it is given checked
(defq m_h (Mover) m_ha (. m_h :add (m_at 0 0 0) (m_at 1 0 0)) m_hb (. m_h :add (m_at 2 0 0) (m_at -1 0 0))
	m_hit_sig {(move-hit block a b way depth ra rb ease arm_a arm_b)})
(assert-true "two coming together, how fast they were closing" (= (. m_h :hit m_ha m_hb (m_at 1 0 0) +double_0 +double_1 +double_1) +double_-2))
(assert-error "a body there is not" (. m_h :hit m_ha 99 (m_at 1 0 0) +double_0 +double_1 +double_1) m_hit_sig)
(assert-error "nor one under 0" (. m_h :hit -1 m_hb (m_at 1 0 0) +double_0 +double_1 +double_1) m_hit_sig)
(assert-error "a way of two numbers" (. m_h :hit m_ha m_hb (doubles +double_1 +double_0) +double_0 +double_1 +double_1) m_hit_sig)
(assert-error "an ease that is no double" (. m_h :hit m_ha m_hb (m_at 1 0 0) +double_0 +double_1 +double_1 1) m_hit_sig)
(assert-error "an arm of two numbers"
	(. m_h :hit m_ha m_hb (m_at 1 0 0) +double_0 +double_1 +double_1 :nil (doubles +double_1 +double_0)) m_hit_sig)
(assert-error "a Mover's own of nine"
	(move-hit (slice (. m_h :block) 0 9) m_ha m_hb (m_at 1 0 0) +double_0 +double_1 +double_1 :nil :nil :nil) m_hit_sig)

;two boxes meeting, (:boxes), all in VP, move-boxes: the same doubles, to
;the bit, as the sums in Lisp, kept here as they were, on random boxes,
;both free, either the app's to move, or the one a fixed thing
(import "lib/math/quaternion.inc")
(defq +tb_least +double_1/2 +tb_rounds 4 +tb_gyre (/ +double_2 (n2d 9))
	*tb_signs* (list +double_-1 +double_1))
(defun tb-body (mover id h)
	(defq spin (elem-get (get :spins mover) id))
	(cond
		((= (elem-get (get :kinematic mover) id) 1) (list (elem-get (get :vels mover) id) spin +double_0 +double_0))
		(:t (bind '(hx hy hz) h)
			(defq inv_m (elem-get (get :inv_mass mover) id))
			(list (elem-get (get :vels mover) id) spin inv_m (/ inv_m (* (+ (* hx hx) (* hy hy) (* hz hz)) +tb_gyre))))))
(defun tb-corners (mover id h n depth)
	(bind '(hx hy hz) h)
	(defq q (slice (elem-get (get :spins mover) id) +whirl_turn_first +whirl_size) out (list))
	(each (lambda (sx)
			(each (lambda (sy)
					(each (lambda (sz) (push out (quat-vec3-rot q (doubles (* sx hx) (* sy hy) (* sz hz)))))
						*tb_signs*))
				*tb_signs*))
		*tb_signs*)
	(defq floor (- (reduce max (map (# (vec-dot %0 n)) out)) depth))
	(filter (# (> (vec-dot %0 n) floor)) out))
(defun tb-kicks (contacts way a b bounce grind)
	(bind '(va sa ma ia) a)
	(defq wa (slice sa 0 3) wb (const (doubles +double_0 +double_0 +double_0)) vb wb mb +double_0 ib +double_0)
	(when b (bind '(vb sb mb ib) b) (setq wb (slice sb 0 3)))
	(defq at (lambda (ra rb) (nums-sub (nums-add va (vec-cross-3d wa ra)) (nums-add vb (vec-cross-3d wb rb))))
		kick (lambda (ra rb n j)
			(nums-sub va (nums-scale n (* j ma)) va)
			(setq wa (nums-sub wa (nums-scale (vec-cross-3d ra n) (* j ia))))
			(when b
				(nums-add vb (nums-scale n (* j mb)) vb)
				(setq wb (nums-add wb (nums-scale (vec-cross-3d rb n) (* j ib))))))
		share (lambda (ra rb n)
			(defq an (vec-cross-3d ra n) bn (vec-cross-3d rb n))
			(+ ma mb (* (vec-dot an an) ia) (* (vec-dot bn bn) ib)))
		es (map (lambda ((ra rb)) (if (> (vec-dot (at ra rb) way) +tb_least) bounce +double_0)) contacts))
	(when (> (+ ma mb) +double_0)
		(times +tb_rounds
			(each (lambda ((ra rb) e)
					(defq in (vec-dot (at ra rb) way))
					(when (> in +double_0)
						(defq j (/ (* (+ +double_1 e) in) (share ra rb way)))
						(kick ra rb way j)
						(defq vc (at ra rb) vt (nums-sub vc (nums-scale way (vec-dot vc way))) st (vec-length vt))
						(when (> st +double_0)
							(defq t (nums-scale vt (recip st)))
							(kick ra rb t (min (/ st (share ra rb t)) (* grind j))))))
				contacts es))
		(elem-set sa 0 (first wa)) (elem-set sa 1 (second wa)) (elem-set sa 2 (third wa))
		(when b (elem-set sb 0 (first wb)) (elem-set sb 1 (second wb)) (elem-set sb 2 (third wb)))))
(defun tb-boxes (m a b way depth ha hb bounce grind)
	(defq ba (tb-body m a ha))
	(cond
		(b (defq pa (. m :place a) pb (. m :place b) back (nums-scale way +double_-1)
				contacts (cat (map (# (list %0 (nums-sub (nums-add pa %0) pb))) (tb-corners m a ha way depth))
					(map (# (list (nums-sub (nums-add pb %0) pa) %0)) (tb-corners m b hb back depth)))
				bb (tb-body m b hb) ma (third ba) mb (third bb))
			(tb-kicks contacts way ba bb bounce grind)
			(when (> (+ ma mb) +double_0)
				(if (> ma +double_0) (. m :shove a (nums-scale way (/ (* depth ma) (neg (+ ma mb)))) :t))
				(if (> mb +double_0) (. m :shove b (nums-scale way (/ (* depth mb) (+ ma mb))) :t))))
		((> (third ba) +double_0)
			(tb-kicks (map (# (list %0 %0)) (tb-corners m a ha way depth)) way ba :nil bounce grind)
			(. m :shove a (nums-scale way (neg depth)) :t))))

;a seeded run of numbers, a double from lo to hi, a way of length 1, a turn
(defq tb_seed 1234567)
(defun tb-num (lo hi)
	(setq tb_seed (logand (+ (* tb_seed 1103515245) 12345) 0x7fffffff))
	(+ lo (* (- hi lo) (/ (n2d tb_seed) (const (n2d 0x7fffffff))))))
(defun tb-unit (n)
	(defq v (doubles))
	(times n (push v (tb-num +double_-1 +double_1)))
	(nums-scale v (recip (sqrt (nums-dot v v)))))
(defun tb-vec (k) (doubles (tb-num (neg k) k) (tb-num (neg k) k) (tb-num (neg k) k)))

;a case: the two, their numbers, made the same in two movers
(defun tb-case (kind)
	(defq h (list (tb-vec +double_2) (tb-vec +double_2)) h (map (# (map (const abs) %0)) h)
		bodies (map (lambda (_)
				(list (tb-vec +double_2) (tb-vec +double_4) (cat (tb-vec +double_2) (tb-unit 4)) (tb-num +double_1/4 +double_4)))
			'(0 1))
		way (tb-unit 3) depth (tb-num +double_0 +double_1/2) bounce (tb-num +double_0 +double_1) grind (tb-num +double_0 +double_1))
	(list kind h bodies way depth bounce grind))
(defun tb-mover (c)
	(bind '(kind h bodies &ignore) c)
	(defq m (Mover))
	(each (lambda ((p v s mass))
			(. m :set (. m :add (cat p) (cat v) (cat s) (doubles +double_0 +double_0 +double_0)) :mass mass))
		bodies)
	(if (or (= kind 1) (= kind 4)) (. m :set 0 :kinematic :t))
	(if (= kind 2) (. m :set 1 :kinematic :t))
	m)
(defun tb-state (m)
	(str (get :vels m) (get :spins m) (get :shoves m)))
(defq tb_same 0 tb_moved 0 tb_cases 400)
(times tb_cases
	(defq c (tb-case (% tb_seed 5)) m_n (tb-mover c) m_l (tb-mover c) before (tb-state m_n))
	(bind '(kind (ha hb) _ way depth bounce grind) c)
	(defq b (if (>= kind 3) :nil 1))
	(. m_n :boxes 0 b way depth ha hb bounce grind)
	(tb-boxes m_l 0 b way depth ha hb bounce grind)
	(if (eql (tb-state m_n) (tb-state m_l)) (++ tb_same))
	(if (nql (tb-state m_n) before) (++ tb_moved)))
(assert-eq "two boxes meeting, the sums in Lisp to the bit" tb_cases tb_same)
(assert-true "most moved by it" (> tb_moved (/ (* tb_cases 3) 5)))
(defq tb_sig {(move-boxes block places a b way depth ha hb bounce grind)})
(assert-error "a body there is not" (. m_h :boxes m_ha 99 (m_at 1 0 0) +double_0 (list +double_1 +double_1 +double_1) :nil +double_0 +double_0) tb_sig)
(assert-error "half sizes of two" (. m_h :boxes m_ha m_hb (m_at 1 0 0) +double_0 (list +double_1 +double_1) :nil +double_0 +double_0) tb_sig)
(assert-error "a way of two numbers" (. m_h :boxes m_ha :nil (doubles +double_1 +double_0) +double_0 (list +double_1 +double_1 +double_1) :nil +double_0 +double_0) tb_sig)
