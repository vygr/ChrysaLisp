(report-header "Nav")

(import "lib/nav/nav.inc")

;places, near, a straight way and a frame step
(defq +n_eps (/ 1d 1000000d) +n_dt (/ 1d 30d)
	n_near (lambda (a b e) (< (reduce max (map (lambda (x y) (abs (- x y))) a b) 0d) e))
	n_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z)))
	n_d (lambda (a b) (/ (n2d a) (n2d b))))

;a grid of 3 by 3 a unit apart, each linked to those across and along
(defq n_g (graph))
(each! (lambda () (graph-node n_g (n_at (% (!) 3) 0 (/ (!) 3)))) '() 0 9)
(each! (lambda ()
		(defq i (!))
		(if (< (% i 3) 2) (graph-link n_g i (inc i)))
		(if (< i 6) (graph-link n_g i (+ i 3))))
	'() 0 9)

;a wall: the links of the middle row shut, by the cost now, or gone
(defq n_shut (lambda (g a b) (if (and (/= (/ a 3) (/ b 3)) (or (= (/ a 3) 1) (= (/ b 3) 1)) (/= (% a 3) 2)) :nil
		(vec-dist (graph-place g a) (graph-place g b)))))

;;;;;;;;
; spring
;;;;;;;;

(defq n_spring (lambda (zeta)
	(defq x 0d v 0d top 0d)
	(times 300
		(defq r (spring-step x v 1d +n_dt 2d zeta))
		(setq x (first r) v (second r) top (max top x)))
	(list x top)))
(assert-true "damped just enough, there and never past"
	(progn (bind '(x top) (n_spring 1d)) (and (< (abs (- x 1d)) (n_d 1 100)) (<= top 1d))))
(assert-true "damped less, it swings past" (> (second (n_spring (n_d 3 10))) (n_d 11 10)))

;;;;;
; Nav
;;;;;

;along a path from off it: on it and level, its path on along -z
(defq n_nav (Nav (n_at 3 0 0) (n_at 0 0 -1)) n_least 0d)
(def n_nav :cruise 4d)
(. n_nav :routed (nav-path-resample (list (n_at 0 0 0) (n_at 0 0 -200)) 1d))
(times 450 (. n_nav :step +n_dt) (setq n_least (min n_least (first (get :at n_nav)))))
(assert-list-eq "follows onto its path, and never far past it, up at its speed, facing along it, upright" '(:t :t :t :t :t) (list
	(< (abs (first (get :at n_nav))) (n_d 5 100))
	(> n_least (neg (n_d 15 100)))
	(< (abs (- (get :speed n_nav) 4d)) (n_d 1 100))
	(if (n_near (get :way n_nav) (n_at 0 0 -1) (n_d 1 100)) :t)
	(> (second (get :up n_nav)) (n_d 999 1000))))

;a turn eased, :lerp, the same
(defq n_nav (Nav (n_at 3 0 0) (n_at 1 0 0)))
(def n_nav :steer :lerp :rate 3d :cruise 4d)
(. n_nav :routed (nav-path-resample (list (n_at 0 0 0) (n_at 0 0 -200)) 1d))
(times 450 (. n_nav :step +n_dt))
(assert-true "eased onto its path from across it" (< (abs (first (get :at n_nav))) (n_d 1 10)))

;to a goal and stopping there
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :stop :t :cruise 3d)
(. n_nav :go (n_at 0 0 -20))
(times 600 (. n_nav :step +n_dt))
(assert-list-eq "got there, and stopped, there" '(:t :t :t) (list
	(get :arrived n_nav)
	(< (abs (get :speed n_nav)) (n_d 1 10))
	(< (vec-dist (get :at n_nav) (n_at 0 0 -20)) (n_d 15 10))))

;a tour, round and round, each stop told
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :cruise 4d :near 2d :next_fn nav-next-tour :count 0
	:tour (list (n_at 0 0 -12) (n_at 12 0 -12) (n_at 12 0 0) (n_at 0 0 0))
	:arrive_fn (lambda (nav) (def nav :count (inc (get :count nav)))))
(. n_nav :go (nav-next-tour n_nav))
(times 900 (. n_nav :step +n_dt))
(assert-true "round its tour" (>= (get :count n_nav) 4))

;by a graph, round the wall
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :cost_fn n_shut :smooth 0)
(. n_nav :go (n_at 0 0 2))
(assert-true "a route by the gap" (some (lambda (p) (n_near p (n_at 2 0 1) +n_eps)) (get :path n_nav)))

;by a graph, from and to the nearest nodes that will do, not the nearest:
;here is nearest node 0, and a walker that may not start there starts at 3
(defq n_from (doubles 0d 0d (n_d 4 10)) n_nav (Nav n_from (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :step 10d :smooth 0)
(. n_nav :go (n_at 2 0 0))
(assert-true "with none said, from the nearest" (n_near (second (get :path n_nav)) (n_at 0 0 0) +n_eps))
(defq n_nav (Nav n_from (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :step 10d :smooth 0 :ok_fn (lambda (g n) (/= n 0)))
(. n_nav :go (n_at 2 0 0))
(assert-true "from the nearest that will do" (n_near (second (get :path n_nav)) (n_at 0 0 1) +n_eps))
(assert-true "and to the one asked for" (n_near (last (get :path n_nav)) (n_at 2 0 0) +n_eps))
(defq n_nav (Nav n_from (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :step 10d :smooth 0 :ok_fn (lambda (g n) (/= n 2)))
(. n_nav :go (n_at 2 0 0))
(assert-true "to the nearest that will do, then on to the place"
	(and (not (n_near (elem-get (get :path n_nav) -3) (n_at 2 0 0) +n_eps)) (n_near (last (get :path n_nav)) (n_at 2 0 0) +n_eps)))
(defq n_nav (Nav n_from (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :step 10d :smooth 0 :ok_fn (lambda (g n) :nil))
(. n_nav :go (n_at 2 0 0))
(assert-eq "none will do, just here" 1 (length (get :path n_nav)))
;a place by the way, its nearest node not one that will do: by the
;nearest that will. By the corner node 8 is the middle of the far row, 7
(defq n_nav (Nav n_from (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :step 10d :smooth 0)
(. n_nav :go (n_at 2 0 0) (list (n_at 2 0 2)))
(assert-true "by the way, with none said, its nearest" (some (# (n_near %0 (n_at 2 0 2) +n_eps)) (get :path n_nav)))
(defq n_nav (Nav n_from (n_at 0 0 1)))
(def n_nav :route_fn nav-route-graph :graph n_g :step 10d :smooth 0 :ok_fn (lambda (g n) (< n 8)))
(. n_nav :go (n_at 2 0 0) (list (n_at 2 0 2)))
(assert-true "by the way, by the nearest that will do"
	(and (notany (# (n_near %0 (n_at 2 0 2) +n_eps)) (get :path n_nav))
		(some (# (or (n_near %0 (n_at 1 0 2) +n_eps) (n_near %0 (n_at 2 0 1) +n_eps))) (get :path n_nav))))

;by a graph, on a link with the nearest node behind: a route back to that
;node and out again comes back along itself, and one that follows it by
;nav-aim-follow alone, its aim so far on along the path, has it where it
;stands, and stops. Three nodes in a line, 4 apart
(defq n_row (graph) n_pace (const (/ 1d 20d))
	n_follow (lambda (start goal)
		;a walker led by the aim alone, a pace a step: where it is after
		;600, and the least x it was at
		(defq nav (Nav start (n_at 1 0 0)) at (cat start) least (first start))
		(def nav :route_fn nav-route-graph :graph n_row :step 0.5d :smooth 1 :predict 0d :lead_least 0.7d)
		(. nav :go goal)
		(times 600
			(def nav :at at)
			(defq d (nums-sub (nav-aim-follow nav 0d) at) l (vec-length d))
			(if (> l +n_eps) (setq at (nums-add at (nums-scale d (/ (min n_pace l) l)))))
			(setq least (min least (first at))))
		(list at least (get :path nav))))
(each (# (graph-node n_row (n_at %0 0 0))) '(0 4 8))
(graph-link n_row 0 1)
(graph-link n_row 1 2)
(bind '(n_end n_least n_path) (n_follow (n_at 1 0 0) (n_at 8 0 0)))
(assert-true "on a link, the node behind is no part of the route" (notany (# (< (first %0) 1d)) n_path))
(assert-true "it never goes back" (>= n_least 1d))
(assert-true "and gets there" (n_near n_end (n_at 8 0 0) 0.5d))
(bind '(n_end n_least n_path) (n_follow (n_at 2 0 0) (n_at 8 0 0)))
(assert-true "nor from half way along it" (and (>= n_least 2d) (n_near n_end (n_at 8 0 0) 0.5d)))
(bind '(n_end n_least n_path) (n_follow (n_at 1 0 0) (n_at 7 0 0)))
(assert-true "a place on the last link, not on to its node and back" (notany (# (> (first %0) 7d)) n_path))
(assert-true "and there" (n_near n_end (n_at 7 0 0) 0.5d))
(bind '(n_end n_least n_path) (n_follow (n_at 1 0 2) (n_at 8 0 0)))
(assert-true "off the link, further than :near, by its nearest node as before"
	(and (some (# (n_near %0 (n_at 0 0 0) 0.5d)) n_path) (n_near n_end (n_at 8 0 0) 0.5d)))
(bind '(n_end n_least n_path) (n_follow (n_at -1 0 0) (n_at 8 0 0)))
(assert-true "before the first node, through it" (some (# (n_near %0 (n_at 0 0 0) 0.5d)) n_path))
;a link that climbs, a stair: on it, the node at its foot behind
(defq n_row (graph))
(each (lambda ((x y)) (graph-node n_row (n_at x y 0))) '((0 0) (4 2) (8 2)))
(graph-link n_row 0 1)
(graph-link n_row 1 2)
(bind '(n_end n_least n_path) (n_follow (doubles 1d 0.5d 0d) (n_at 8 2 0)))
(assert-true "on a link that climbs, the same" (and (>= n_least 1d) (n_near n_end (n_at 8 2 0) 0.5d)))

;a route that comes later: it heads for its goal meanwhile
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :route_fn (lambda (nav from to via) :nil))
(. n_nav :go (n_at 10 0 0))
(assert-eq "waiting on its route" :t (get :pending n_nav))
(times 30 (. n_nav :step +n_dt))
(assert-true "turned for its goal meanwhile" (> (first (get :way n_nav)) 0d))
(. n_nav :routed (list (get :at n_nav) (n_at 10 0 0)))
(assert-eq "its route come" :nil (get :pending n_nav))
(. n_nav :routed (list (n_at 10 0 -10)) :t)
(assert-eq "more of it on the end" 3 (length (get :path n_nav)))

;a rock on its way, a ball: round it, never into it
(defq n_rock (n_at 0 0 -15) n_ball (lambda (p) (- (vec-dist p n_rock) 3d)) n_close 100d)
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :cruise 4d :field_fn n_ball :clear 2d :body 1d
	:avoid_fn nav-avoid-field :move_fn nav-move-field)
(. n_nav :go (n_at 0 0 -30))
(times 450 (. n_nav :step +n_dt) (setq n_close (min n_close (n_ball (get :at n_nav)))))
(assert-list-eq "never into the rock, and past it" '(:t :t) (list
	(>= n_close (n_d 99 100))
	(< (third (get :at n_nav)) -20d)))

;the same by a cone of ways, each asked how near the rock it goes, a
;nimbler turn, as a thing near what is in its way has
(defq n_close 100d n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :cruise 4d :k 3d :clear 2d :avoid_fn nav-avoid-cone
	:clear_fn (lambda (nav way)
		(defq at (get :at nav) to (nums-sub n_rock at) t (max 0d (min 10d (nums-dot to way))))
		(n_ball (nums-add at (nums-scale way t)))))
(. n_nav :go (n_at 0 0 -30))
(times 450 (. n_nav :step +n_dt) (setq n_close (min n_close (n_ball (get :at n_nav)))))
(assert-list-eq "round the rock by the cone, and past it by the cone" '(:t :t) (list
	(> n_close 1d)
	(< (third (get :at n_nav)) -20d)))

;stuck: against a wall it can not go through, told so
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :stucks 0 :stuck_fn (lambda (nav) (def nav :stucks (inc (get :stucks nav))))
	:move_fn (lambda (nav to dt) (doubles (first to) (second to) (max -5d (third to)))))
(. n_nav :go (n_at 0 0 -30))
(times 300 (. n_nav :step +n_dt))
(assert-true "stuck, and told" (> (get :stucks n_nav) 0))

;a player's: the stick right, it turns right, leaning into it
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :aim_fn nav-aim-pointer :up_fn nav-up-lean :stick (list 1d 0d) :lean 2d)
(times 15 (. n_nav :step +n_dt))
(assert-list-eq "turned right, leaning into it" '(:t :t) (list
	(> (first (get :way n_nav)) 0d)
	(> (first (get :up n_nav)) 0d)))

;a stick: nothing in its dead middle, bent past it, its sign kept, full at
;the edge
(assert-list-eq "dead in the middle, bent, gentle near the middle, full at the edge" '(:t :t :t) (list
	(= (nav-stick 0.05d 0.1d 2d) 0d)
	(< (nav-stick 0.55d 0.1d 2d) 0.3d)
	(if (n_near (list (nav-stick -1d 0.1d 2d)) (list -1d) +n_eps) :t)))

;a player's turn: toward the stick, and still the step the stick is let
;go, upright
(defq n_nav (Nav (n_at 0 0 0) (n_at 0 0 -1)))
(def n_nav :stick (list 1d 0d))
(times 15 (nav-turn-pointer n_nav +n_dt))
(assert-true "a player's turn right" (> (first (get :way n_nav)) 0d))
(def n_nav :stick :nil)
(defq n_way (cat (get :way n_nav)))
(nav-turn-pointer n_nav +n_dt)
(assert-true "still as the stick is let go" (n_near (get :way n_nav) n_way 0.001d))
(assert-true "upright, leant no more than it may" (> (second (get :up n_nav)) 0.5d))

;its state, kept and set again
(defq n_state (. n_nav :state) n_other (Nav (n_at 5 5 5) (n_at 1 0 0)))
(. n_other :state n_state)
(assert-true "its state set again" (and (n_near (get :at n_other) (get :at n_nav) +n_eps)
	(n_near (get :way n_other) (get :way n_nav) +n_eps)))
