(report-header "Physics")

(import "lib/physics/world.inc")
(import "lib/consts/numbers.inc")

;the types of the things here, each its own bit; a mask the types a thing
;meets or a look finds
(bits +type 0
	(bit a b))

(defun tw-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defq +tw_dt (/ +double_1 (n2d 60))
	tw_ball (list (doubles +double_0 +double_0 +double_0) :nil (list :sphere +double_1))
	tw_box (list (doubles +double_0 +double_0 +double_0) (quat-axis-angle (tw-at 1 0 0) (const (n2d 0.3))) (list :box +double_2 +double_1/2 +double_1/2)))

;two things of a kind with no handler: the Mover's hit, a bounce apart
(defq tw (Physics (tw-at 100 100 100) +double_8)
	tw_a (. tw :add :rock (tw-at 10 10 10) tw_ball :vel (tw-at 5 0 0) :type +type_a)
	tw_b (. tw :add :rock (tw-at 13 10 10) tw_ball :vel (tw-at -5 0 0) :type +type_a))
(times 30 (. tw :step +tw_dt))
(assert-true "of no handler, they bounce apart"
	(and (< (first (. (. tw :mover) :vel tw_a)) +double_0) (> (first (. (. tw :mover) :vel tw_b)) +double_0)))
(assert-eq "each of its kind" :rock (. tw :kind tw_b))

;a handler of two kinds, told of them its way round, whichever the world
;finds first
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_met (list)
	tw_ship (. tw :add :ship (tw-at 13 10 10) tw_ball :vel (tw-at -5 0 0) :type +type_a)
	tw_rock (. tw :add :rock (tw-at 10 10 10) tw_ball :vel (tw-at 5 0 0) :type +type_a))
(. tw :on :rock :ship (lambda (a b way depth stands) (push tw_met (list a b (first way)))))
(times 30 (. tw :step +tw_dt))
(assert-true "the handler told" (nempty? tw_met))
(assert-true "the rock first, the ship second, each time"
	(every (lambda ((a b &ignore)) (and (= a tw_rock) (= b tw_ship))) tw_met))
(assert-true "and as they first met, the way from the rock to it" (> (third (first tw_met)) +double_0))
(assert-true "and nothing else done of them: they pass through"
	(> (first (. (. tw :mover) :vel tw_rock)) +double_0))

;a thing that tumbles: its box turned as it spins, the world following
(defq tw (Physics (tw-at 100 100 100) +double_8)
	tw_t (. tw :add :crate (tw-at 50 50 50) tw_box :tumble :t :scale +double_2 :type +type_a))
(. (. tw :mover) :spin tw_t (tw-at 0 0 2))
(times 20 (. tw :step +tw_dt))
(defq tw_q (. (. tw :mover) :turned tw_t))
(assert-true "it has turned" (< (first tw_q) (const (n2d 0.99))))
(assert-true "its box turned as it is, after its fit"
	(eql (str (. (. tw :collide) :turned (. tw :body tw_t))) (str (quat-mul tw_q (second tw_box)))))
(assert-true "its bound as big as it is" (eql (str (. tw :bound tw_t)) (str (list :box +double_4 +double_1 +double_1))))

;two in one another: of a mask without each other's type they pass, and
;of every type again they are parted
(defq tw (Physics (tw-at 100 100 100) +double_8)
	tw_in (map (# (. tw :add :rock %0 tw_ball :type +type_a)) (list (tw-at 10 10 10) (tw-at 11 10 10))))
(defun tw-apart () (vec-dist (. (. tw :mover) :place (first tw_in)) (. (. tw :mover) :place (second tw_in))))
(each (# (. tw :mask %0 +type_b)) tw_in)
(times 30 (. tw :step +tw_dt))
(assert-eq "meeting other types only, left as they were" +double_1 (tw-apart))
(each (# (. tw :mask %0 +collide_all)) tw_in)
(times 60 (. tw :step +tw_dt))
(assert-true "meeting all, parted" (> (tw-apart) (const (n2d 1.9))))

;looking: the things near, by their numbers; and one gone
(defq tw_n (. tw :add :rock (tw-at 52 50 50) tw_ball :type +type_a))
(assert-true "near a place, the things there" (find tw_n (map (const first) (. tw :near (tw-at 52 50 50) +double_1))))
(. tw :remove tw_n)
(assert-true "one gone, not near" (not (find tw_n (map (const first) (. tw :near (tw-at 52 50 50) +double_1)))))

;a shape that is a bound alone; a thing the app moves, kinematic, not
;moved by what meets it, the other shoved all of the way; one that meets
;only its own type passes the other by. No type, or 0, is refused
(defq tw (Physics :nil +double_8)
	tw_k (. tw :add :flight (tw-at 10 10 10) (list :sphere +double_2) :kinematic :t :type +type_a)
	tw_c (. tw :add :craft (tw-at 12 10 10) (list :sphere +double_1) :vel (tw-at -3 0 0) :type +type_a)
	tw_away (. tw :add :craft (tw-at 10 11 10) (list :sphere +double_1) :type +type_b :mask +type_b))
(assert-true "a bound alone its shape" (eql (str (. tw :bound tw_k)) (str (list :sphere +double_2))))
(times 30 (. tw :step +tw_dt))
(assert-true "the one the app moves where it was" (eql (str (. (. tw :mover) :place tw_k)) (str (tw-at 10 10 10))))
(assert-true "the other bounced and shoved off it" (> (first (. (. tw :mover) :place tw_c)) (const (n2d 12.9))))
(assert-true "one that meets only its own type passed by" (eql (str (. (. tw :mover) :place tw_away)) (str (tw-at 10 11 10))))
(assert-error "a thing of no type" (. tw :add :craft (tw-at 1 1 1) (list :sphere +double_1)) {a type or a mask})
(assert-error "a thing of mask 0" (. tw :add :craft (tw-at 1 1 1) (list :sphere +double_1) :type +type_a :mask 0) {a type or a mask})

;a sense round a thing, of a kind of its own: what is in it told to its
;handler, the thing first, with how many steps the test stands for, and
;nothing bounced
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_felt (list)
	tw_sun (. tw :add :rock (tw-at 50 50 50) tw_ball :type +type_a)
	tw_pull (. tw :sense tw_sun :pull +double_8)
	tw_moon (. tw :add :rock (tw-at 55 50 50) tw_ball :type +type_a))
(. tw :on :pull :rock (lambda (a b way depth stands) (push tw_felt (list a b (first way) stands))))
(times 3 (. tw :step +tw_dt))
(assert-true "what is in the sense told" (nempty? tw_felt))
(assert-true "the thing of the sense first, the way to the other, one step a test"
	(every (lambda ((a b wx stands)) (and (= a tw_sun) (= b tw_moon) (> wx +double_0) (= stands 1))) tw_felt))
(assert-true "nothing bounced by it" (eql (str (. (. tw :mover) :place tw_moon)) (str (tw-at 55 50 50))))
(assert-true "its senses, the one" (eql (str (. tw :senses tw_sun)) (str (list tw_pull))))

;a thing's drift, tumble and shove the author's own, shared: the world
;moves them in place
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_at (tw-at 20 20 20) tw_drift (tw-at 6 0 0)
	tw_spin (doubles +double_0 +double_0 +double_1 +double_1 +double_0 +double_0 +double_0)
	tw_own (. tw :add :crate tw_at tw_box :vel tw_drift :spin tw_spin :type +type_a))
(times 30 (. tw :step +tw_dt))
(assert-true "its own place moved" (> (first tw_at) (const (n2d 22.9))))
(assert-true "its own tumble turned" (< (elem-get tw_spin +whirl_w) (const (n2d 0.99))))
(assert-true "and its box with it"
	(eql (str (. (. tw :collide) :turned (. tw :body tw_own))) (str (quat-mul (slice tw_spin +whirl_turn_first +whirl_size) (second tw_box)))))

;a thing of another shape, its mesh come, or made another size: its body
;made again, what it senses kept
(defq tw_sense (. tw :sense tw_own :near +double_4))
(. tw :shape tw_own tw_ball)
(assert-true "of another shape" (eql (str (. tw :bound tw_own)) (str (list :sphere +double_1))))
(. tw :scale tw_own +double_3)
(assert-true "as big as said" (eql (str (. tw :bound tw_own)) (str (list :sphere +double_3))))
(assert-true "its sense kept" (eql (str (. tw :senses tw_own)) (str (list tw_sense))))
(assert-eq "of its kind still" :crate (. tw :kind tw_own))

;a world of things met every so many steps, a part a step: two that touch
;are told of once in as many, the test standing for them all
(defq tw (Physics (tw-at 100 100 100) +double_8 4) tw_met (list)
	tw_a (. tw :add :rock (tw-at 10 10 10) tw_ball :type +type_a) tw_b (. tw :add :rock (tw-at 11 10 10) tw_ball :type +type_a))
(. tw :on :rock :rock (lambda (a b way depth stands) (push tw_met stands)))
(times 8 (. tw :step +tw_dt))
(assert-true "met every fourth step, each test standing for four" (eql (str tw_met) "(4 4)"))
;a thing of its own every in such a world, a player met every step: it
;and a slow one that touch are told each step, each test standing for 1,
;as it is the one tested more often
(defq tw (Physics (tw-at 100 100 100) +double_8 4) tw_met (list)
	tw_slow (. tw :add :rock (tw-at 50 50 50) tw_ball :type +type_a)
	tw_quick (. tw :add :ship (tw-at 51 50 50) tw_ball :type +type_a :every 1))
(. tw :on :ship :rock (lambda (a b way depth stands) (push tw_met (list a b stands))))
(times 8 (. tw :move +double_0) (. tw :meet))
(assert-eq "a thing of every 1 in a world of every 4 is met each step" 8 (length tw_met))
(assert-true "the thing first, its test standing for 1"
	(every (lambda ((a b stands)) (and (= a tw_quick) (= b tw_slow) (= stands 1))) tw_met))
(undef (env) 'tw_slow 'tw_quick)
;a thing of parts: bodies of a thing of no shape of its own, each placed
;by the author. What meets a part meets the thing, its handler told, and
;which part it was is (:met); its parts do not meet each other
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_met (list) tw_turn (doubles +double_1 +double_0 +double_0 +double_0)
	tw_craft (. tw :add :craft (tw-at 50 50 50) :nil :type +type_a)
	tw_left (. tw :part tw_craft (list :sphere +double_1))
	tw_right (. tw :part tw_craft (list :box +double_1 +double_1 +double_1) tw_turn)
	tw_rock (. tw :add :rock (tw-at 60 50 50) tw_ball :type +type_a))
(. tw :on :craft :rock (lambda (a b way depth stands)
	(push tw_met (list a b (first (. tw :met)) (second (. tw :met)) (first way)))))
(. tw :on :rock :rock (lambda (a b way depth stands) (push tw_met :rocks)))
(. tw :move +double_0)
(. tw :meet)
(assert-eq "parts at their thing's place, two of one thing, meet nothing" '() tw_met)
(. tw :part_at tw_left (tw-at 40 50 50))
(. tw :part_at tw_right (tw-at 59 50 50) tw_turn)
(. tw :move +double_0)
(. tw :meet)
(assert-eq "a part placed by a rock: the thing's handler told the once" 1 (length tw_met))
(bind '(tw_a tw_b tw_ba tw_bb tw_wx) (first tw_met))
(assert-true "of the thing and the rock, the way from the part to it" (and (= tw_a tw_craft) (= tw_b tw_rock) (> tw_wx +double_0)))
(assert-true "and (:met) says which part, and the rock's body" (and (= tw_ba tw_right) (= tw_bb (. tw :body tw_rock))))
(assert-true "the part where it was placed, as far as it reaches"
	(and (= (first (. (. tw :collide) :centre tw_right)) (const (n2d 59))) (> (. (. tw :collide) :reach tw_right) +double_1)))
(clear tw_met)
(. tw :unpart tw_right)
(. tw :part_at tw_left (tw-at 61 50 50))
(. tw :move +double_0)
(. tw :meet)
(assert-true "a part let go of meets no more, the other moved there does"
	(and (= (length tw_met) 1) (= (third (first tw_met)) tw_left)))
(clear tw_met)
(. tw :remove tw_craft)
(. tw :move +double_0)
(. tw :meet)
(assert-eq "a thing gone, its parts with it" '() tw_met)
(undef (env) 'tw_turn 'tw_craft 'tw_left 'tw_right 'tw_rock 'tw_a 'tw_b 'tw_ba 'tw_bb 'tw_wx)

;a static environment: fixed things, in groups, a chunk of it made as it
;is wanted and let go of together. A thing that meets one is bounced and
;shoved off it, all of the way; fixed things never meet each other
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_told (list)
	tw_s1 (. tw :fix :chunk_a :stone (tw-at 20 10 10) (list :box +double_2 +double_2 +double_2) :type +type_a)
	tw_s2 (. tw :fix :chunk_a :stone (tw-at 21 10 10) (list :sphere +double_2) :type +type_a)
	tw_s3 (. tw :fix :chunk_b :stone (tw-at 40 10 10) tw_ball :scale +double_3 :type +type_a)
	tw_fish (. tw :add :fish (tw-at 16 10 10) (list :sphere +double_1) :vel (tw-at 4 0 0) :type +type_a))
(. tw :on :stone :stone (lambda (a b way depth stands) (push tw_told :stones)))
(assert-true "a fixed thing its bound, so big" (eql (str (. (. tw :collide) :bound tw_s3)) (str (list :sphere +double_3))))
(times 90 (. tw :step +tw_dt))
(assert-true "a thing bounced off a fixed one" (< (first (. (. tw :mover) :vel tw_fish)) +double_0))
(assert-true "never in it" (< (first (. (. tw :mover) :place tw_fish)) (const (n2d 17.01))))
(assert-true "the fixed where it was" (eql (str (. (. tw :collide) :centre tw_s1)) (str (tw-at 20 10 10))))
(assert-true "two fixed that touch never told of" (empty? tw_told))
;a handler of a thing's kind and a fixed one's, the fixed by its own number
(. tw :on :fish :stone (lambda (fish stone way depth stands) (push tw_told (list fish stone (first way)))))
(. (. tw :mover) :impulse tw_fish (tw-at 12 0 0))
(times 60 (. tw :step +tw_dt))
(assert-true "told of the thing and the fixed one it met, each time"
	(and (nempty? tw_told) (every (lambda ((f s wx)) (and (= f tw_fish) (find s (list tw_s1 tw_s2)))) tw_told)))
(assert-true "and as they first met, the way from the thing to it" (> (third (first tw_told)) +double_0))
;a group let go of, all of it
(. tw :unfix :chunk_a)
(assert-true "a group gone, its things gone" (not (. (. tw :collide) :centre tw_s1)))
(assert-true "the other group there" (. (. tw :collide) :centre tw_s3))
(assert-true "what looks finds only what is there" (eql (str (map (const first) (. (. tw :collide) :near (tw-at 40 10 10) +double_1))) (str (list tw_s3))))
;the world's own looks say a fixed thing by its number too, as a handler does
(assert-true "the world's look, a fixed thing by its own number"
	(eql (str (map (const first) (. tw :near (tw-at 40 10 10) +double_1))) (str (list tw_s3))))
(assert-true "the world's region, the same"
	(eql (str (map (const first) (. tw :within (list :sphere +double_1) (tw-at 40 10 10)))) (str (list tw_s3))))
(assert-eq "the world's cast, the same" tw_s3 (first (. tw :cast (tw-at 40 10 20) (tw-at 0 0 -1) (const (n2d 20)))))

;a cast skips a thing, its body and its parts: one that looks out from
;inside itself, and what is past the first a shot meets
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_reach (const (n2d 50)) tw_fine (const (/ +double_1 (n2d 1000)))
	tw_gun (. tw :add :ship (tw-at 10 10 10) tw_ball :type +type_a)
	tw_arm (. tw :part tw_gun (list :sphere +double_1) :nil (tw-at 3 0 0))
	tw_near (. tw :add :rock (tw-at 20 10 10) tw_ball :type +type_a)
	tw_far (. tw :add :rock (tw-at 30 10 10) tw_ball :type +type_a))
(. tw :step +tw_dt)
(assert-eq "a cast from inside a thing, itself" tw_gun (first (. tw :cast (tw-at 10 10 10) (tw-at 1 0 0) tw_reach)))
(assert-eq "that thing skipped, its part too, the next" tw_near
	(first (. tw :cast (tw-at 10 10 10) (tw-at 1 0 0) tw_reach +double_0 :nil tw_gun)))
(assert-true "and how far to it" (< (abs (- (second (. tw :cast (tw-at 10 10 10) (tw-at 1 0 0) tw_reach +double_0 :nil tw_gun)) +double_9)) tw_fine))
(assert-eq "the first met skipped, the one past it" tw_far
	(first (. tw :cast (tw-at 15 10 10) (tw-at 1 0 0) tw_reach +double_0 :nil tw_near)))
;a fixed thing skipped by its number in a list, as it is its own body: a
;wall between, and the one behind it
(defq tw_wall (. tw :fix :chunk :stone (tw-at 25 10 10) (list :box +double_1/2 +double_4 +double_2) :type +type_a)
	tw_back (. tw :fix :chunk :stone (tw-at 40 10 10) (list :box +double_1/2 +double_4 +double_2) :type +type_a))
(assert-eq "a wall past the first, met" tw_wall
	(first (. tw :cast (tw-at 22 10 10) (tw-at 1 0 0) tw_reach)))
(assert-eq "the wall skipped, the thing behind it" tw_far
	(first (. tw :cast (tw-at 22 10 10) (tw-at 1 0 0) tw_reach +double_0 :nil (list tw_wall))))
(assert-eq "both walls skipped, of a ray that meets no other, nothing" :nil
	(. tw :cast (tw-at 22 13 10) (tw-at 1 0 0) tw_reach +double_0 :nil (list tw_wall tw_back)))
(assert-eq "one of them skipped, the other" tw_back
	(first (. tw :cast (tw-at 22 13 10) (tw-at 1 0 0) tw_reach +double_0 :nil (list tw_wall))))

;pairs of two kinds gathered, not told one at a time: each (:meet) the
;nums holds them, three numbers a pair, the thing of the first kind, of
;the second, and how many steps, put there by the sweep itself; the same
;nums each time, emptied first
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_told (list)
	tw_sun (. tw :add :star (tw-at 50 50 50) tw_ball :type +type_a)
	tw_r1 (. tw :add :rock (tw-at 53 50 50) tw_ball :type +type_a)
	tw_r2 (. tw :add :rock (tw-at 50 54 50) tw_ball :type +type_a)
	tw_far (. tw :add :rock (tw-at 80 80 80) tw_ball :type +type_a)
	tw_stone (. tw :fix :here :stone (tw-at 46 50 50) tw_ball :type +type_a))
(. tw :sense tw_sun :pull +double_8)
(defq tw_pulled (. tw :gather :pull :rock) tw_stoned (. tw :gather :stone :pull))
(. tw :on :rock :star (lambda (a b way depth stands) (push tw_told (list a b))))
(. tw :step +tw_dt)
(assert-true "those in the sense gathered, the sense's thing first, a step each"
	(eql (str (sort (partition tw_pulled 3) (# (- (second %0) (second %1)))))
		(str (list (nums tw_sun tw_r1 1) (nums tw_sun tw_r2 1)))))
(assert-true "kinds given the other way about, as given: a fixed thing by its own number, then the sense's thing"
	(eql (str tw_stoned) (str (nums tw_stone tw_sun 1))))
(assert-true "nothing told of them, nor bounced by them" (and (empty? tw_told)
	(eql (str (. (. tw :mover) :place tw_r1)) (str (tw-at 53 50 50)))))
(. tw :step +tw_dt)
(assert-eq "the same nums each step, emptied first, two pairs again" 6 (length tw_pulled))

;a kept volume: a thing need not be an object, one of no shape is a
;place, that carries what the author gives it, and with a sense round it
;knows what is near it: what is in the sense kept by the sweep itself,
;the things, as of its last look, no handler run; its pairs let go of,
;none listed, unless their kinds have a handler, then told as well
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_told (list) tw_far (tw-at 80 80 80)
	tw_mid (. tw :add :middle (tw-at 50 50 50) :nil :info (list :heap 7) :type +type_a)
	tw_r1 (. tw :add :rock (tw-at 53 50 50) tw_ball :type +type_a)
	tw_r2 (. tw :add :rock (tw-at 50 46 50) tw_ball :type +type_a)
	tw_r3 (. tw :add :rock tw_far tw_ball :type +type_a)
	tw_stone (. tw :fix :here :stone (tw-at 50 50 54) tw_ball :type +type_a)
	tw_sense (. tw :sense tw_mid :reach +double_8)
	tw_held (. tw :keep tw_sense))
(defun tw-held () (sort (map (const identity) tw_held) (const -)))
(assert-true "a thing carries what the author gave it" (eql (str (. tw :info tw_mid)) (str (list :heap 7))))
(. tw :info tw_r1 :mine)
(assert-eq "or is given later" :mine (. tw :info tw_r1))
(assert-true "one given nothing, nothing" (not (. tw :info tw_r2)))
(. tw :step +tw_dt)
(assert-true "what is in the sense kept, the things, a fixed one its own number"
	(eql (str (tw-held)) (str (sort (list tw_r1 tw_r2 tw_stone) (const -)))))
(assert-true "none of its pairs listed, there is nothing to tell them to"
	(notany (lambda ((a b &ignore)) (or (= a tw_sense) (= b tw_sense))) (. (. tw :collide) :pairs)))
(assert-true "kept by that sweep too" (eql (str (tw-held)) (str (sort (list tw_r1 tw_r2 tw_stone) (const -)))))
;one comes in, moved in place, and one goes
(each! (lambda (v) (elem-set tw_far (!) v)) (list (tw-at 50 53 50)))
(. tw :remove tw_r1)
(. tw :step +tw_dt)
(assert-true "one come into it and one gone, as it is now" (eql (str (tw-held)) (str (sort (list tw_r2 tw_r3 tw_stone) (const -)))))
(assert-true "asked again, the same nums" (eql (str (. tw :keep tw_sense)) (str tw_held)))
(. tw :on :reach :rock (lambda (a b way depth stands) (push tw_told (list a b))))
(. tw :step +tw_dt)
(assert-true "kinds with a handler, told as well as kept"
	(and (eql (str (sort (map (const second) tw_told) (const -))) (str (sort (list tw_r2 tw_r3) (const -))))
		(every (# (= (first %0) tw_mid)) tw_told)
		(eql (str (tw-held)) (str (sort (list tw_r2 tw_r3 tw_stone) (const -))))))
(. tw :remove tw_r2)
(assert-true "a thing gone carries nothing" (not (. tw :info tw_r2)))

;two that meet with no handler are bounced by the sweep itself, in VP,
;the Mover's hit: no pair of them comes back to be told, off a fixed
;thing too, the ground
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_va (tw-at 1 0 0) tw_vb (tw-at -1 0 0) tw_vc (tw-at 0 -1 0)
	tw_a (. tw :add :ball (tw-at 50 50 50) tw_ball :vel tw_va :type +type_a)
	tw_b (. tw :add :ball (tw-at 51.5 50 50) tw_ball :vel tw_vb :type +type_a)
	tw_c (. tw :add :ball (tw-at 20 21.5 20) tw_ball :vel tw_vc :type +type_a)
	tw_floor (. tw :fix :here :stone (tw-at 20 20 20) tw_ball :type +type_a))
(. (. tw :collide) :refile)
(assert-true "no pair of them listed" (empty? (. (. tw :collide) :pairs)))
(assert-true "and they are bounced apart, each its share" (and (< (first tw_va) +double_0) (> (first tw_vb) +double_0)))
(assert-true "one off a fixed thing, all of the way" (> (second tw_vc) +double_0))

;a flock, of what a sense keeps of the things that move, its mask their
;type and not the stones': how many, their middle, their mean velocity, and
;the push from those nearer than near, the nearer the more
(defq tw (Physics (tw-at 100 100 100) +double_8)
	tw_f1 (. tw :add :fish (tw-at 50 50 50) tw_ball :vel (tw-at 1 0 0) :type +type_b :mask +type_b)
	tw_f2 (. tw :add :fish (tw-at 52.5 50 50) tw_ball :vel (tw-at 0 1 0) :type +type_b :mask +type_b)
	tw_f3 (. tw :add :fish (tw-at 50 54 50) tw_ball :vel (tw-at 0 0 1) :type +type_b :mask +type_b)
	tw_f4 (. tw :add :fish (tw-at 80 80 80) tw_ball :type +type_b :mask +type_b)
	tw_stone (. tw :fix :here :stone (tw-at 50 50 47) tw_ball :type +type_a)
	tw_kept (. tw :keep (. tw :sense tw_f1 :mates +double_8 +type_b)))
(assert-true "nothing kept yet, no flock" (not (. tw :flock tw_f1 tw_kept +double_3)))
(. tw :step +tw_dt)
(defq tw_mover (. tw :mover) tw_flock (. tw :flock tw_f1 tw_kept +double_3)
	tw_p2 (. tw_mover :place tw_f2) tw_p3 (. tw_mover :place tw_f3))
(defq +tw_close (n2d 0.0001))
(defun tw-near? (a b) (< (reduce (lambda (m x) (max m (abs x))) (nums-sub a b) +double_0) +tw_close))
(assert-eq "the two near it, not itself, the far one nor the stone" 2 (first tw_flock))
;the native refuses what is no flock of this world
(defq tw_flock_sig {(move-flock kept thing near places vels middle velocity push) wrong_types})
(assert-error "a thing there is not" (. tw :flock 99999 tw_kept +double_3) tw_flock_sig)
(assert-error "one kept there is not" (. tw :flock tw_f1 (nums 99999) +double_3) tw_flock_sig)
(assert-error "nor one under 0" (. tw :flock tw_f1 (nums -1) +double_3) tw_flock_sig)
(assert-error "kept that is a list" (. tw :flock tw_f1 (list tw_f1) +double_3) tw_flock_sig)
(assert-true "their middle" (tw-near? (second tw_flock) (nums-scale (nums-add tw_p2 tw_p3) +double_1/2)))
(assert-true "their mean velocity" (tw-near? (third tw_flock) (tw-at 0 0.5 0.5)))
(defq tw_away (nums-sub (. tw_mover :place tw_f1) tw_p2))
(assert-true "pushed from the one nearer than near, near over how near, not from the other"
	(tw-near? (elem-get tw_flock 3) (nums-scale tw_away (/ +double_3 (nums-dot tw_away tw_away)))))

;a world whose only bodies are a sense and what is fixed: a place that
;knows what is near it, with no shaped thing that moves, is swept too
(defq tw (Physics (tw-at 100 100 100) +double_8)
	tw_stone (. tw :fix :here :stone (tw-at 50 50 52) tw_ball :type +type_a)
	tw_mid (. tw :add :middle (tw-at 50 50 50) :nil :type +type_b)
	tw_sense (. tw :sense tw_mid :heap +double_4) tw_held (. tw :keep tw_sense))
(. tw :step +tw_dt)
(assert-true "a sense alone with the fixed, filled" (eql (str tw_held) (str (list tw_stone))))
(. tw :unsense tw_sense)
(assert-eq "a sense gone, nothing left to sweep" 0 (get :bodied tw))
(defq tw_sense (. tw :sense tw_mid :heap +double_4))
(. tw :remove tw_mid)
(assert-eq "a thing gone, its senses with it" 0 (get :bodied tw))

;how far a thing's bound reaches round its middle, kept as it is shaped
(defq tw (Physics (tw-at 100 100 100) +double_8)
	tw_a (. tw :add :rock (tw-at 10 10 10) tw_ball :scale +double_3 :type +type_a)
	tw_b (. tw :add :rock (tw-at 30 10 10) (list :box +double_3 +double_4 (const (n2d 12))) :type +type_a))
(assert-true "a ball's reach its size" (= (. tw :reach tw_a) +double_3))
(assert-true "a box's its corner" (= (. tw :reach tw_b) (const (n2d 13))))
(. tw :scale tw_a +double_2)
(assert-true "kept as it is shaped again" (= (. tw :reach tw_a) +double_2))

;a thing asleep: not moved, met only by what moves and as heavy as can be
;to it, two asleep never meeting; woken, as it was
(defq tw (Physics (tw-at 100 100 100) +double_8) tw_met (list)
	tw_s (. tw :add :part (tw-at 50 50 50) tw_ball :vel (tw-at 0 -5 0) :type +type_a)
	tw_t (. tw :add :part (tw-at 51 50 50) tw_ball :type +type_a)
	tw_m (. tw :add :shot (tw-at 46 50 50) tw_ball :vel (tw-at 10 0 0) :type +type_a))
(. tw :on :part :part (lambda (a b way depth stands) (push tw_met (list a b))))
(.-> tw (:sleep tw_s) (:sleep tw_t))
(assert-true "asleep" (and (. tw :asleep? tw_s) (. tw :asleep? tw_t) (not (. tw :asleep? tw_m))))
(assert-true "its bodies still" (elem-get (get :stills (. tw :collide)) (. tw :body tw_s)))
(times 20 (. tw :step +tw_dt))
(assert-true "not moved, its drift gone" (tw-near? (. (. tw :mover) :place tw_s) (tw-at 50 50 50)))
(assert-true "two asleep never meet" (empty? tw_met))
(assert-true "what moves is bounced off it, it not moved"
	(and (< (first (. (. tw :mover) :vel tw_m)) +double_0) (tw-near? (. (. tw :mover) :place tw_s) (tw-at 50 50 50))))
(assert-true "found by a look" (find tw_s (map (const first) (. tw :within (list :sphere +double_2) (tw-at 50 50 50)))))
(. tw :wake tw_s)
(assert-true "woken" (not (. tw :asleep? tw_s)))
(. tw :step +tw_dt)
(assert-true "woken, it meets the other asleep" (nempty? tw_met))
(. (. tw :mover) :push tw_s (tw-at 0 -10 0))
(times 5 (. tw :step +tw_dt))
(assert-true "and is moved again" (< (second (. (. tw :mover) :place tw_s)) (const (n2d 49.9))))
(. tw :remove tw_t)
(assert-eq "one asleep gone, none still" 0 (get :still_n (. tw :collide)))

;things made asleep, moved, woken and let go of between one look and the
;next, hundreds, the grids made again only now and then: each look as
;every box asked by hand
(defq tw (Physics (tw-at 0 0 0) +double_8) tw_all (list) tw_wrong 0 tw_found 0)
(defq +tw_hundred (n2d 100))
(defun tw-any (most) (/ (n2d (random (* most 100))) +tw_hundred))
(times 600
	(defq op (random 10))
	(cond
		((or (< op 6) (< (length tw_all) 20))
			(push tw_all (defq o (. tw :add :part (doubles (tw-any 60) (tw-any 60) (tw-any 60)) (list :box +double_1 +double_2 +double_1) :type +type_a)))
			(if (< op 5) (. tw :sleep o)))
		((< op 8) (defq o (elem-get tw_all (random (length tw_all))))
			(if (. tw :asleep? o) (. tw :wake o) (. tw :sleep o)))
		(:t (defq i (random (length tw_all)) o (elem-get tw_all i))
			(elem-set tw_all i (last tw_all)) (pop tw_all)
			(. tw :remove o)))
	;a look's edges never just on a box's, which touches it and no more
	(defq at (nums-add (doubles (tw-any 60) (tw-any 60) (tw-any 60)) (const (nums-scale (tw-at 1 1 1) (/ +double_1 (n2d 256))))) lo (nums-sub at (tw-at 6 6 6)) hi (nums-add at (tw-at 6 6 6))
		got (sort (map (const first) (. tw :within (list :box +double_6 +double_6 +double_6) at)) (const -))
		by_hand (sort (filter (lambda (o)
			(bind '(alo ahi) (. tw :aabb o))
			(and (every (const <) alo hi) (every (const >) ahi lo))) tw_all) (const -)))
	(setq tw_found (+ tw_found (length got)))
	(unless (eql (str got) (str by_hand)) (++ tw_wrong)))
(assert-eq "600 looks, each what is there" 0 tw_wrong)
(assert-true "and something is" (> tw_found 600))

;two kinds of boxes the sweep kicks apart itself, (:boxes), all in VP, as
;a handler of them in Lisp that says which way and how deep and has the
;Mover's (:boxes) do: a heap of random boxes fallen on a floor and on each
;other, every place, velocity and spin of it the same bits each step. All
;its kinds are, as a handler is told once the sweep is done, what the sweep
;does itself as it finds it
(defq +tw_60 (n2d 60))
(defq +tb_bounce (const (n2d 0.15)) +tb_grind (const (n2d 0.6)) +tb_lean (const (n2d 0.7)) +tb_bias +double_3 +tb_most (const (n2d 0.2))
	tb_met 0 tb_up 0)
(defun tb-any (most) (* (n2d most) (/ (n2d (- (random 2001) 1000)) (const (n2d 1000)))))
(defun tb-vec (most) (doubles (tb-any most) (tb-any most) (tb-any most)))
(defun tb-hit (world a b fixed way depth)
	(defq mover (. world :mover) collide (get :collide world))
	(++ tb_met)
	(when (< (abs (second way)) +tb_lean)
		(bind '(alo ahi) (. world :aabb a))
		(bind '(blo bhi) (if fixed (. collide :aabb b) (. world :aabb b)))
		(defq close (if fixed (. mover :vel a) (nums-sub (. mover :vel a) (. mover :vel b)))
			oy (- (min (second ahi) (second bhi)) (max (second alo) (second blo))))
		(when (and (> (* (second close) (second close)) (+ (* (first close) (first close)) (* (third close) (third close))))
				(< oy (* depth +tb_bias)))
			(++ tb_up)
			(setq way (if (< (+ (second alo) (second ahi)) (+ (second blo) (second bhi))) (tw-at 0 1 0) (tw-at 0 -1 0))
				depth (min oy depth +tb_most))))
	(. mover :boxes a (if fixed :nil b) way depth (rest (. world :bound a)) (if fixed :nil (rest (. world :bound b))) +tb_bounce +tb_grind))
(defun tb-heap (rules)
	(defq world (Physics (tw-at 0 0 0) +double_8))
	(cond
		(rules (each (# (. world :boxes (first %0) (second %0) +tb_bounce +tb_grind +tb_lean +tb_bias +tb_most)) '((:part :part) (:slab :part) (:slab :slab) (:part :floor) (:slab :floor))))
		(:t (. world :on :part :part (lambda (a b way depth &) (tb-hit (second tb_worlds) a b :nil way depth)))
			(. world :on :slab :part (lambda (a b way depth &) (tb-hit (second tb_worlds) a b :nil way depth)))
			(. world :on :slab :slab (lambda (a b way depth &) (tb-hit (second tb_worlds) a b :nil way depth)))
			(. world :on :part :floor (lambda (a b way depth &) (tb-hit (second tb_worlds) a b :t way depth)))
			(. world :on :slab :floor (lambda (a b way depth &) (tb-hit (second tb_worlds) a b :t way depth)))))
	(. world :fix :all :floor (tw-at 0 -1 0) (list :box +tw_60 +double_1 +tw_60) :type +type_a)
	world)
(defq tb_worlds (list (tb-heap :t) (tb-heap :nil)) tb_things (list))
(times 60
	(defq at (tb-vec 5) half (doubles (tb-any 1) (tb-any 1) (tb-any 1)) half (nums-add (nums-abs half) (const (doubles +double_1/5 +double_1/5 +double_1/5)))
		at (doubles (first at) (+ +double_7 (second at)) (third at)) drift (tb-vec 6)
		spin (cat (tb-vec 2) (quat-axis-angle (vec-norm (nums-add (tb-vec 1) (const (doubles +double_0 +double_0 +double_2)))) (tb-any 3)))
		kind (elem-get '(:part :part :slab) (random 3)))
	(push tb_things (last (map (# (. %0 :add kind (cat at) (cat (list :box) (map identity half)) :type +type_a :vel (cat drift) :spin (cat spin)
		:mass (* (first half) (second half) (third half)) :spin_top +double_3)) tb_worlds))))
(defq tb_wrong 0)
(times 240
	(each (# (defq m (. %0 :mover))
		(each (lambda (id) (. m :push id (const (doubles +double_0 (n2d -0.16) +double_0)))) tb_things)
		(. %0 :step +tw_dt)) tb_worlds)
	(bind '(a b) (map (# (defq m (. %0 :mover)) (str (map (lambda (id) (list (. m :place id) (. m :vel id) (elem-get (get :spins m) id))) tb_things))) tb_worlds))
	(unless (eql a b) (++ tb_wrong)))
(assert-eq "boxes the sweep kicks apart, every step the same bits as a handler's" 0 tb_wrong)
(assert-true "and many met, some parted up and down" (and (> tb_met 1000) (> tb_up 0)))

;a wall fixed to what the author moves, its place and its spin held: where
;its middle is in that, turned as that is; what is loose shoved by it as
;it goes, and it met as before once it is still again
(defq tf (Physics (tw-at 0 0 0) +double_8) tf_at (tw-at 0 0 0) tf_quarter (quat-axis-angle (tw-at 0 0 1) (const (/ +double_pi +double_2)))
	tf_spin (cat (doubles +double_0 +double_0 +double_0) tf_quarter)
	tf_wall (. tf :fix 7 :wall tf_at (list (tw-at 10 0 0) :nil (list :box +double_1 +double_4 +double_4)) :type +type_a :spin tf_spin)
	tf_there (lambda (x y z) (length (. tf :near (tw-at x y z) +double_1/2))))
(assert-list-eq "a wall is where what it is of is turned to" '(1 0) (list (tf_there 0 10 0) (tf_there 10 0 0)))
(assert-list-eq "and lies as that does" '(1 0) (list (tf_there 3 10 0) (tf_there 0 13 0)))
(each (# (elem-set tf_spin (+ +whirl_turn_first (!)) %0)) (quat-unity))
(defq tf_ball (. tf :add :ball (tw-at 14 0 0) (list :sphere +double_1) :type +type_a))
(. tf :step +tw_dt)
(assert-list-eq "still, it stays" '(1 0) (list (tf_there 0 10 0) (tf_there 10 0 0)))
(. (. tf :collide) :still tf_wall :nil)
(. tf :step +tw_dt)
(assert-list-eq "not still, it goes as that does" '(0 1) (list (tf_there 0 10 0) (tf_there 10 0 0)))
(times 60 (elem-set tf_at 0 (+ (first tf_at) +double_1/10)) (. tf :step +tw_dt))
(assert-true "and shoves what is loose out of its way" (>= (first (. (. tf :mover) :place tf_ball)) (const (n2d 17))))
(. tf :unfix 7)
(assert-eq "let go of, there no more" 0 (tf_there 16 0 0))

;a thing of boxes fixed to it off its middle, (:part) of an offset: each
;goes and turns with it, nothing placed by the author
(defq +tp_near (/ +double_1 (n2d 1000000)) +tp_box `'(:box ,+double_1 ,+double_1 ,+double_1) tp_no_spin (doubles +double_0 +double_0 +double_0))
(defun tp-near? (a b) (< (vec-dist a b) +tp_near))
(defun tp-spin (turn) (cat tp_no_spin turn))
(defun tp-world ()
	(defq world (Physics (tw-at 0 0 0) +double_8))
	(. world :boxes :part :part +double_1/2 +double_1/2)
	world)
(defq tp_world (tp-world) tp_thing (. tp_world :add :part (tw-at 10 0 0) :nil :type +type_a :spin (tp-spin tf_quarter) :vel (tw-at 1 0 0))
	tp_part (. tp_world :part tp_thing +tp_box :nil (tw-at 4 0 0)) tp_middle (lambda () (. (. tp_world :collide) :centre tp_part)))
(assert-true "a part of an offset is where that is in the thing as it is turned" (tp-near? (tp_middle) (tw-at 10 4 0)))
(times 8 (. tp_world :step +double_1/4))
(assert-true "and goes with it" (tp-near? (tp_middle) (tw-at 12 4 0)))
(. tp_world :sleep tp_thing)
(assert-true "asleep, it is there yet" (tp-near? (tp_middle) (tw-at 12 4 0)))
(. tp_world :remove tp_thing)
(assert-list-eq "the thing gone, so is its part" '() (. tp_world :near (tw-at 12 4 0) +double_1))

;one box coming down on another, x across: the other of a shape, or of
;none and a part so far off, both as heavy: (velocity spin) of each after
(defun tp-land (own x off)
	(defq world (tp-world) mover (. world :mover) one (. world :add :part (tw-at 0 0 0) (if own +tp_box) :type +type_a :spin (tp-spin (quat-unity))))
	(unless own (. world :part one +tp_box :nil (tw-at off 0 0)))
	(defq two (. world :add :part (doubles (n2d x) (const (n2d 1.9)) +double_0) +tp_box :type +type_a :spin (tp-spin (quat-unity)) :vel (tw-at 0 -2 0)))
	(. world :meet)
	(map (# (list (cat (. mover :vel %0)) (slice (elem-get (get :spins mover) %0) +whirl_rate_first +whirl_turn_first))) (list one two)))
(assert-eq "a part on the middle is as the thing's own box, the same bits" (str (tp-land :t 0 0)) (str (tp-land :nil 0 0)))
(assert-eq "over its middle, but not over the part off it: not met" (str (list (list tp_no_spin tp_no_spin) (list (tw-at 0 -2 0) tp_no_spin))) (str (tp-land :nil 0 4)))
(bind '((tp_v tp_w) (tp_v2 tp_w2)) (tp-land :nil 4 4))
(assert-true "landed on it, it goes down, and turns that side down" (and (< (second tp_v) +double_0) (< (third tp_w) +double_0)))
(assert-true "the harder to turn the slower it goes: less than if hit on its middle" (> (second tp_v) (second (first (first (tp-land :t 0 0))))))
(assert-true "what they had between them they have yet" (tp-near? (nums-add tp_v tp_v2) (tw-at 0 -2 0)))
;about where the first is: the second four across and 1.9 up, slid a
;little by the turn of what it is on; a box of 1 is as hard to
;turn as 2/3 its mass, and one four off as that and four squared
(assert-true "and what they turned" (< (abs (- (+ (* (third tp_w) (const (+ (/ +double_2 +double_3) (* +double_4 +double_4))))
	(* (third tp_w2) (const (/ +double_2 +double_3))) (* +double_4 (second tp_v2)) (* (const (n2d -1.9)) (first tp_v2))) +double_-8)) +tp_near))

;a box coming down on the end of a wall of a thing with no body of its own:
;so far out its mass, and it turned a quarter, or its wall, a long one, if
;either is said to be: (velocity spin) of each after
(defun tp-ship (gyre &optional turned still)
	(defq world (tp-world) mover (. world :mover) ship (. world :add :ship (tw-at 0 0 0) :nil :type +type_a :spin (tp-spin (if (eql turned :thing) tf_quarter (quat-unity))) :mass +double_4 :gyre gyre))
	(. world :boxes :part :wall +double_1/2 +double_1/2)
	(. world :fix :all :wall (tw-at 4 0 0) (if turned (list :box +double_3 +double_1/2 +double_1) +tp_box) :turn (if turned tf_quarter) :type +type_a :of (if still :nil ship))
	(defq box (. world :add :part (doubles +double_4 (n2d (if turned 3.9 1.9)) +double_0) +tp_box :type +type_a :spin (tp-spin (quat-unity)) :vel (tw-at 0 -2 0)))
	(. world :meet)
	(map (# (list (cat (. mover :vel %0)) (slice (elem-get (get :spins mover) %0) +whirl_rate_first +whirl_turn_first))) (list ship box)))
(bind '((tp_v tp_w) (tp_v2 tp_w2)) (tp-ship +double_2))
(assert-true "a wall of a thing hit, the thing is knocked and turned" (and (< (second tp_v) +double_0) (< (third tp_w) +double_0)))
(assert-true "by its mass, what they had between them kept" (tp-near? (nums-add (nums-scale tp_v +double_4) tp_v2) (tw-at 0 -2 0)))
(assert-true "about its middle, as hard to turn as its :gyre says" (< (abs (- (+ (* (third tp_w) (const (* +double_4 +double_4)))
	(* (third tp_w2) (const (/ +double_2 +double_3))) (* +double_4 (second tp_v2)) (* (const (n2d -1.9)) (first tp_v2))) +double_-8)) +tp_near))
(assert-true "mass further out, harder to turn" (> (third (second (first (tp-ship +double_8)))) (third tp_w)))
(assert-eq "a wall of nothing knocks nothing" (str (list tp_no_spin tp_no_spin)) (str (first (tp-ship +double_2 :nil :t))))
;its corners are its own, by how it is turned, not the thing: the same bits
;whether that is turned as it is or not at all
(assert-eq "a wall turned on a thing is met where it is" (str (tp-ship +double_2 :thing)) (str (tp-ship +double_2 :wall)))
(assert-true "stood on end, on its top" (< (second (first (first (tp-ship +double_2 :wall)))) +double_0))

;an L of two boxes let fall on a floor lies on it, in it by no more than a
;heap is, and lies still
(defq tp_world (tp-world) tp_mover (. tp_world :mover))
(. tp_world :boxes :part :floor +tb_bounce +tb_grind +tb_lean +tb_bias +tb_most)
(. tp_world :fix :all :floor (tw-at 0 -1 0) (list :box +tw_60 +double_1 +tw_60) :type +type_a)
(defq tp_ell (. tp_world :add :part (tw-at 0 6 0) :nil :type +type_a :mass +double_8 :spin (tp-spin (quat-axis-angle (tw-at 0 0 1) +double_1/2)) :spin_top +double_3)
	tp_legs (map (lambda ((half off)) (. tp_world :part tp_ell (cat '(:box) (map (const identity) half)) :nil off))
		(list (list (doubles +double_3 +double_1/2 +double_1) (tw-at 1 -1 0)) (list (doubles +double_1/2 +double_2 +double_1) (tw-at -2 1 0)))))
(times 600
	(. tp_mover :push tp_ell (const (doubles +double_0 (n2d -0.16) +double_0)))
	(. tp_world :step +tw_dt))
(defq tp_low (reduce (const min) (map (# (second (first (. (. tp_world :collide) :aabb %0)))) tp_legs) +double_10))
(assert-true "an L lies on the floor" (< (const (n2d -0.3)) tp_low +double_1/4))
(assert-true "and lies still" (and (< (vec-length (. tp_mover :vel tp_ell)) +double_1/2) (< (vec-length (slice (elem-get (get :spins tp_mover) tp_ell) +whirl_rate_first +whirl_turn_first)) +double_1/2)))

;a box in several at once is owed to be put out of each of them, the way each has
;it, and no more than that where two have it the same way: once the one met last
;was all it was owed, and one in the floor and in a wall was left in the floor
(defun tp-owed (&rest walls)
	; (tp-owed (middle half) ...) -> (num num num)
	;what a box about 0 0 0, half 1, that is in so many still ones is owed, hundredths
	(defq world (tp-world) thing (. world :add :part (tw-at 0 0 0) +tp_box :type +type_a :spin (tp-spin (quat-unity))))
	(. world :boxes :part :floor +double_0 +double_0)
	(each (lambda ((middle half)) (. world :fix :all :floor (apply (const doubles) (map (const n2d) middle)) (cat '(:box) (map (const n2d) half)) :type +type_a)) walls)
	(. world :meet)
	(map (# (n2i (floor (+ (* %0 +tw_hundred) +double_1/2)))) (elem-get (get :shoves (. world :mover)) thing)))
(defq tp_floor '((0 -1.75 0) (6 1 6)) tp_wall '((-1.75 0 0) (1 6 6)))
(assert-list-eq "in a floor and in a wall, out of both, whichever is met last" '((25 25 0) (25 25 0))
	(list (tp-owed tp_floor tp_wall) (tp-owed tp_wall tp_floor)))
(assert-list-eq "and in two floors, one a little higher, out of the higher and no further" '((0 25 0) (0 25 0))
	(list (tp-owed tp_floor '((0 -1.875 0) (6 1 6))) (tp-owed '((0 -1.875 0) (6 1 6)) tp_floor)))

;one that is settling is put up out of what is fixed, and not out of another
(defun tp-settled (settle fixed)
	; (tp-settled num :t | :nil) -> num
	;how high a box half 1 comes to be, that is a quarter into one under it, hundredths
	(defq world (tp-world) mover (. world :mover) thing (. world :add :part (tw-at 0 0 0) +tp_box :type +type_a :mask +type_a :spin (tp-spin (quat-unity))))
	(. mover :set thing :settle (n2d settle))
	(. world :boxes :part :floor +double_0 +double_0)
	(if fixed (. world :fix :all :floor (tw-at 0 -1.75 0) (list :box +double_6 +double_1 +double_6) :type +type_a)
		(. world :sleep (. world :add :part (tw-at 0 -1.75 0) +tp_box :type +type_a :mask +type_a :spin (tp-spin (quat-unity)))))
	(times 120 (. world :step +tw_dt))
	(n2i (floor (+ (* (second (. mover :place thing)) +tw_hundred) +double_1/2))))
(assert-list-eq "one that settles comes up out of a floor, and stays as it is in another" '(25 25 25 0)
	(list (tp-settled 0 :t) (tp-settled 2 :t) (tp-settled 0 :nil) (tp-settled 2 :nil)))

;what never moves gives back little of what comes to it, and more if both are
;told to: by the less of the two
(assert-list-eq "a wall gives back by the less of the two that meet" '(100 100 800)
	(map (lambda ((ball wall))
			(defq world (Physics (tw-at 100 100 100) +double_8) thing (. world :add :ball (tw-at 50 50 50) tw_ball :vel (tw-at 1 0 0) :type +type_b :mask +type_a :bounce (n2d ball)))
			(. world :fix :here :stone (tw-at 52.005 50 50) tw_ball :type +type_a)
			(if wall (. world :ground :bounce (n2d wall)))
			(times 4 (. world :step +tw_dt))
			(n2i (+ +double_1/2 (* (const (n2d -1000)) (first (. (. world :mover) :vel thing))))))
		'((0.8 :nil) (0.1 0.8) (0.8 0.8))))
