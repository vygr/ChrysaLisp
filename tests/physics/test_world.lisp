(report-header "Physics")

(import "lib/physics/world.inc")

(defun tw-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defq +tw_dt (/ +double_1 (n2d 60))
	tw_ball (list (doubles +double_0 +double_0 +double_0) :nil (list :sphere +double_1))
	tw_box (list (doubles +double_0 +double_0 +double_0) (quat-axis-angle (tw-at 1 0 0) (n2d 0.3)) (list :box +double_2 +double_1/2 +double_1/2)))

;two things of a kind with no handler: the Mover's hit, a bounce apart
(defq tw (Physics (tw-at 100 100 100) (n2d 8))
	tw_a (. tw :add :rock (tw-at 10 10 10) tw_ball :drift (tw-at 5 0 0))
	tw_b (. tw :add :rock (tw-at 13 10 10) tw_ball :drift (tw-at -5 0 0)))
(times 30 (. tw :step +tw_dt))
(assert-true "of no handler, they bounce apart"
	(and (< (first (. (. tw :mover) :velocity tw_a)) +double_0) (> (first (. (. tw :mover) :velocity tw_b)) +double_0)))
(assert-eq "each of its kind" :rock (. tw :kind tw_b))

;a handler of two kinds, told of them its way round, whichever the world
;finds first
(defq tw (Physics (tw-at 100 100 100) (n2d 8)) tw_met (list)
	tw_ship (. tw :add :ship (tw-at 13 10 10) tw_ball :drift (tw-at -5 0 0))
	tw_rock (. tw :add :rock (tw-at 10 10 10) tw_ball :drift (tw-at 5 0 0)))
(. tw :on :rock :ship (lambda (a b way depth) (push tw_met (list a b (first way)))))
(times 30 (. tw :step +tw_dt))
(assert-true "the handler told" (nempty? tw_met))
(assert-true "the rock first, the ship second, each time"
	(every (lambda ((a b &ignore)) (and (= a tw_rock) (= b tw_ship))) tw_met))
(assert-true "and as they first met, the way from the rock to it" (> (third (first tw_met)) +double_0))
(assert-true "and nothing else done of them: they pass through"
	(> (first (. (. tw :mover) :velocity tw_rock)) +double_0))

;a thing that tumbles: its box turned as it spins, the world following
(defq tw (Physics (tw-at 100 100 100) (n2d 8))
	tw_t (. tw :add :crate (tw-at 50 50 50) tw_box :tumble :t :scale +double_2))
(. (. tw :mover) :spin tw_t (tw-at 0 0 2))
(times 20 (. tw :step +tw_dt))
(defq tw_q (slice (elem-get (get :spins (. tw :mover)) tw_t) 3 7))
(assert-true "it has turned" (< (first tw_q) (n2d 0.99)))
(assert-true "its box turned as it is, after its fit"
	(eql (str (. (. tw :collide) :turned (. tw :body tw_t))) (str (quat-mul tw_q (second tw_box)))))
(assert-true "its bound as big as it is" (eql (str (. tw :bound tw_t)) (str (list :box (n2d 4) +double_1 +double_1))))

;looking: the things near, by their numbers; and one gone
(defq tw_n (. tw :add :rock (tw-at 52 50 50) tw_ball))
(assert-true "near a place, the things there" (find tw_n (map (const first) (. tw :near (tw-at 52 50 50) +double_1))))
(. tw :remove tw_n)
(assert-true "one gone, not near" (not (find tw_n (map (const first) (. tw :near (tw-at 52 50 50) +double_1)))))
