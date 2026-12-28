(report-header "Math: the Space demo's field of rocks, how they meet, the way through them, and the buoys")

(import "apps/demos/space/field.inc")
(import "lib/consts/numbers.inc")
(defq +sf_900 (n2d 900) +sf_1000 (n2d 1000) +sf_100 (n2d 100) +sf_108 (n2d 108) +sf_600 (n2d 600) +sf_0_8 (n2d 0.8) +sf_400 (n2d 400) +sf_0_001 (n2d 0.001) +sf_20 (n2d 20) +sf_500 (n2d 500) +sf_300 (n2d 300) +sf_0_0166 (n2d 0.0166))

;a frame, of seconds; the ship's speed; how straight is straight; how
;near is near enough; and how far out of sight is
(defq +frame_dt (n2d 0.0166) +speed (n2d 24) +straight_least (n2d 0.999) +near_enough (n2d 0.01)
	+sight_far (n2d 300))

;a rock (at drift bulk kind spin patch shove) of numbers given, kind 0, its
;reach 0.9 of its size, as field.inc has it before its mesh comes
(defun sf-rock (x y z vx vy vz bulk)
	(list (doubles (n2d x) (n2d y) (n2d z)) (doubles (n2d vx) (n2d vy) (n2d vz)) (n2d bulk) 0
		(doubles +double_0 +double_0 +double_0 +double_1 +double_0 +double_0 +double_0)
		(doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0)))

;the field moved on so many frames of a 60th, met a part a frame, by its
;world of lib/physics as the app has it
(defun sf-run (frames)
	(defq dt +frame_dt)
	(rocks-world)
	(times frames
		(rocks-move dt)
		(rocks-collide dt)))

(defun sf-x (rock) (first (first rock)))
(defun sf-vx (rock) (first (second rock)))

;the box goes on every way, the shortest way across it
(defq sf_way (way-from-eye (doubles +sf_900 (const (n2d -700)) (const (n2d 120))) (doubles +double_0 +double_0 +double_0)))
(assert-true "a way across the box, the shortest" (= (first sf_way) (const (n2d -100))))
(assert-true "and the other way" (= (second sf_way) +sf_300))
(assert-true "a short way as it is" (= (third sf_way) (const (n2d 120))))

;made: as many as it says, in clusters, each its big rock first
(setq rocks (make-rocks))
(assert-eq "as many rocks as it says" +rock_count (length rocks))
(assert-eq "as many clusters" +clusters (length clusters))
(assert-true "a cluster's big rock first, the rest smaller"
	(every (lambda (members)
			(defq big (third (elem-get rocks (first members))))
			(some! (# (< (third (elem-get rocks %0)) big)) (list members) :t 1 -1))
		clusters))

;a head on meeting: they crunch, little rebound, the small one thrown back
;the more, and what moves of them is kept
(setq rocks (list (sf-rock 400 500 500 5 0 0 10) (sf-rock 460 500 500 -5 0 0 20)))
(defq sf_before (+ (* +sf_1000 (sf-vx (first rocks))) (* (const (n2d 8000)) (sf-vx (second rocks)))))
(sf-run 400)
(defq sf_after (+ (* +sf_1000 (sf-vx (first rocks))) (* (const (n2d 8000)) (sf-vx (second rocks)))))
(assert-true "they meet and part, not through each other" (< (sf-x (first rocks)) (sf-x (second rocks))))
(assert-true "the small one thrown back" (< (sf-vx (first rocks)) +double_0))
(assert-true "little rebound, a crunch: they part slower than they met"
	(< (- (sf-vx (second rocks)) (sf-vx (first rocks))) +double_3))
(assert-true "what moves of them kept, to a part in a hundred"
	(< (abs (- sf_after sf_before)) (* (abs sf_before) (const (n2d 0.01)))))
(assert-true "a hit heard" (> (length hits) 0))

;the way through: of headings round the way wanted, a safe one
(defun sf-way (thrill)
	(defq t (thread-start (doubles +double_0 +double_0 +double_0) +speed (doubles +double_0 +double_0 +double_-1)
			(doubles +double_1 +double_0 +double_0) (doubles +double_0 +double_1 +double_0) thrill))
	(while (not (nums? t)) (setq t (thread-step t 7)))
	t)
(defun sf-straight? (way) (> (third (map (const neg) way)) +straight_least))
(setq rocks (list))
(assert-true "nothing in the way, straight on" (sf-straight? (sf-way :t)))
(setq rocks (list (sf-rock 0 0 -120 0 0 0 15)))
(assert-true "a rock dead ahead, turned from" (not (sf-straight? (sf-way :nil))))
(setq rocks (list (sf-rock -24 0 -120 0 0 0 8) (sf-rock 24 0 -120 0 0 0 8)))
(assert-true "a gap ahead, through it" (sf-straight? (sf-way :t)))
(setq rocks (list (sf-rock 35 0 -150 0 0 0 8) (sf-rock 65 0 -150 0 0 0 8)))
(assert-true "open ahead and a gap to the right, the tour guide goes for the gap" (> (first (sf-way :t)) +double_1/5))
(assert-true "and the mouse's way, the safest near the pointer, stays straight" (sf-straight? (sf-way :nil)))

;a buoy: red with a rock close by, green with none
(setq rocks (list (sf-rock 100 100 100 0 0 0 10)))
(setq buoys (list (list (doubles +sf_100 +sf_100 +sf_108) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0))
	(list (doubles +sf_600 +sf_600 +sf_600) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0))))
(buoy-look 0)
(buoy-look 1)
(assert-true "a buoy by a rock reads danger" (> (third (first buoys)) +sf_0_8))
(assert-true "not jumped out of it" (= (third (first (first buoys))) +sf_108))
(setq buoy_turns (list (doubles +double_1 +double_0 +double_0 +double_0) (doubles +double_1 +double_0 +double_0 +double_0)))
(defq sf_bw (rocks-world))
(buoys-shaped (list (doubles +double_0 +double_0 +double_0) :nil (list :box +double_1/2 +double_1 +double_1/2)) +double_1 +double_0)
(assert-true "a buoy a body in the world, a box, after the rocks" (eql (first (. sf_bw :bound (first (. sf_bw :bodies 1)))) :box))
(times 30 (rocks-move +sf_0_0166) (. sf_bw :refile) (rocks-collide +sf_0_0166))
(defq sf_buoy_off (- (third (first (first buoys))) +sf_108) sf_rock_off (- +sf_100 (third (first (first rocks)))))
(assert-true "but they part over the frames, by the world and the field's mover" (> (+ sf_buoy_off sf_rock_off) (const (n2d 1.4))))
(assert-true "the rock the more, the buoy as heavy as a big rock" (> sf_rock_off (* +double_10 (abs sf_buoy_off))))
(assert-true "one in open space reads none" (= (third (second buoys)) +double_0))

;the dust of space: a rock blasted away slowed to its cruise, one
;drifting slower than it not slowed at all
(setq rocks (list (sf-rock 100 100 100 40 0 0 10) (sf-rock 600 600 600 0 2 0 10)) buoys (list) buoy_turns (list))
(times 1200 (rocks-move +sf_0_0166))
(assert-true "a rock blasted away down to its cruise in time"
	(< (const (n2d 12)) (first (. (field-mover) :vel 0)) (const (n2d 12.1))))
(assert-true "one drifting slower than its cruise as it was" (eql (. (field-mover) :vel 1) (doubles +double_0 +double_2 +double_0)))

;a buoy's gravity: a small rock off in its reach, too small to pull, drawn
;in toward it
(setq rocks (list (sf-rock 100 100 200 0 0 0 10)))
(setq buoys (list (list (doubles +sf_100 +sf_100 +sf_108) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0)))
	buoy_turns (list (doubles +double_1 +double_0 +double_0 +double_0)))
(defq sf_gw (rocks-world))
(buoys-shaped (list (doubles +double_0 +double_0 +double_0) :nil (list :box +double_1/2 +double_1 +double_1/2)) +double_1 +double_0)
(times 80 (rocks-move +sf_0_0166) (. sf_gw :refile) (rocks-collide +sf_0_0166))
(assert-true "a rock in a buoy's reach drawn toward it" (< (third (. (field-mover) :vel 0)) +double_0))

;a blast: its front throws the rocks it goes over out from it, a small
;one faster than a big one, and leaves one out of its reach as it was
(setq rocks (list (sf-rock 520 500 500 0 0 0 5) (sf-rock 480 500 500 0 0 0 40) (sf-rock 800 500 500 0 0 0 5)))
(assert-eq "its front not yet at them, none moved" 0 (rocks-blast (doubles +sf_500 +sf_500 +sf_500) +double_0 +double_10))
(assert-eq "its front gone over them, those in its reach moved" 2
	(rocks-blast (doubles +sf_500 +sf_500 +sf_500) +double_10 +sf_400))
(assert-true "out from it" (and (> (sf-vx (first rocks)) +double_0) (< (sf-vx (second rocks)) +double_0)))
(assert-true "a small one faster than a big one" (> (sf-vx (first rocks)) (* +double_4 (abs (sf-vx (second rocks))))))
(assert-true "one out of its reach as it was" (= (sf-vx (third rocks)) +double_0))
(assert-true "a place in a rock is in it" (eql (rock-at (doubles (const (n2d 522)) +sf_500 +sf_500)) (first rocks)))
(assert-true "and one between is not" (not (rock-at (doubles (const (n2d 650)) +sf_500 +sf_500))))
(setq rocks (list (sf-rock 505 500 500 0 0 0 2) (sf-rock 505 500 500 0 0 0 2)))
(rocks-blast (doubles +sf_500 +sf_500 +sf_500) +double_0 +sf_400)
(assert-true "a missile's kicks a small rock close by no faster than its most"
	(< (sf-vx (first rocks)) (+ +blast_kick_most +sf_0_001)))
(setq rocks (list (sf-rock 505 500 500 0 0 0 2)))
(rocks-blast (doubles +sf_500 +sf_500 +sf_500) +double_0 +sf_400 (const (n2d 360)) (const (n2d 1200)) :t)
(assert-true "a nuke's harder, but no faster than its most, so its pieces are seen to fly"
	(< (* +double_2 +blast_kick_most) (sf-vx (first rocks)) (+ +nuke_kick_most +sf_0_001)))

;tumbling: a rock struck off its middle spins about the way across where
;it was struck and the way the strike went, one struck through its middle
;not at all; and it turns, its quaternion staying of length 1
(defun sf-spin (rock) (slice (elem-get rock +asteroid_spin) +whirl_rate_first +whirl_turn_first))
(setq rocks (list (sf-rock 500 500 500 0 0 0 10) (sf-rock 700 500 500 0 0 0 10)))
(rock-strike (first rocks) (doubles +sf_500 (const (n2d 504)) (const (n2d 491))) (doubles +double_0 +double_0 +double_1))
(bind '(wx wy wz) (sf-spin (first rocks)))
(assert-true "struck above its middle going along z, it spins about x" (and (> wx +double_1/10) (= wy +double_0) (= wz +double_0)))
(rock-strike (second rocks) (doubles (const (n2d 700)) +sf_500 (const (n2d 491))) (doubles +double_0 +double_0 +double_1))
(assert-true "struck through its middle, not at all" (every (# (= %0 +double_0)) (sf-spin (second rocks))))
(times 120 (rocks-move +frame_dt))
(bind '(qw qx qy qz) (slice (elem-get (first rocks) +asteroid_spin) +whirl_turn_first +whirl_size))
(assert-true "it has turned, about x" (and (< qw (const (n2d 0.99))) (> (abs qx) +double_1/10) (< (abs qy) +sf_0_001)))
(assert-true "its quaternion of length 1" (< (abs (- (+ (* qw qw) (* qx qx) (* qy qy) (* qz qz)) +double_1)) (const (/ +double_1 (n2d 1000000)))))
(assert-true "the matrix of it turns up about x" (< (abs (elem-get (quat-mat4x4 (slice (elem-get (first rocks) +asteroid_spin) +whirl_turn_first +whirl_size)) 4)) +sf_0_001))

;a buoy at a swarm calm long enough goes to a cluster with none, and one
;in open space stays, however calm
(setq rocks (make-rocks) buoys (make-buoys))
(defq sf_taken (map (# (elem-get %0 4)) buoys) sf_open (last buoys) sf_open_at (cat (first sf_open)))
(elem-set (first buoys) 5 +calm_looks)
(elem-set sf_open 5 (* 2 +calm_looks))
(buoys-restation (doubles +double_0 +double_0 +double_0) +double_0)
(assert-true "the calm one at a cluster with none" (not (find (elem-get (first buoys) 4) sf_taken)))
(assert-eq "its count of calm begun again" 0 (elem-get (first buoys) 5))
(assert-true "the one in open space where it was" (eql (first sf_open) sf_open_at))

;a cluster put in orbit again moves only its rocks out of sight: one by the
;eye stays where it is, the others go, so none is seen to go or come
(setq rocks (make-rocks) buoys (list))
(defq sf_members (first clusters) sf_near (elem-get rocks (second sf_members))
	sf_near_at (cat (first sf_near)) sf_eye (nums-add (first sf_near) (doubles +double_3 +double_0 +double_0))
	sf_others (map! (# (cat (first (elem-get rocks %0)))) (list sf_members) 2 -1))
(clusters-summarise)
(cluster-again 0 sf_eye (const (n2d 60)))
(assert-true "the one by the eye where it was" (eql (first sf_near) sf_near_at))
(assert-true "some of the others put in orbit again"
	(some (lambda (was) (nql (first (elem-get rocks (elem-get sf_members (+ (!) 2)))) was)) sf_others))

;a buoy's colour eased to its hazard's: calm at a swarm green, calm in open
;space ice blue
(setq buoys (list (list (doubles +sf_100 +sf_100 +sf_100) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_red) 0 0 0 0 0 (doubles +double_0 +double_0 +double_0))
	(list (doubles +sf_600 +sf_600 +sf_600) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_red) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0))))
(times 300 (buoys-move +sf_0_0166))
(defun sf-near (a b) (every (# (< (abs (- %0 %1)) +near_enough)) a b))
(assert-true "calm at a swarm, green" (sf-near (elem-get (first buoys) 3) +buoy_green))
(assert-true "calm in open space, ice blue" (sf-near (elem-get (second buoys) 3) +buoy_blue))
;a cluster in sight with no buoy, a big rock left alone: too few rocks
;to hold a buoy's interest, none brought to it
(setq rocks (list (sf-rock 500 500 200 0 0 0 30)) clusters (list (list 0))
	buoys (list (list (doubles +sf_100 +sf_100 +sf_900) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) 7 +calm_looks 0 0 0 (doubles +double_0 +double_0 +double_0))))
(defq sf_eye (doubles +sf_500 +sf_500 +sf_500))
(clusters-summarise)
(buoys-bring sf_eye (const (n2d 540)))
(assert-eq "a big rock alone brought no buoy" 7 (elem-get (first buoys) 4))
;one with rocks enough brought one, from a swarm gone calm out of sight:
;put out past where buoys are drawn, and on its way in to it
(setq rocks (list (sf-rock 500 500 200 0 0 0 30) (sf-rock 540 500 200 0 0 0 5) (sf-rock 460 500 200 0 0 0 5))
	clusters (list (list 0 1 2)))
(clusters-summarise)
(buoys-bring sf_eye (const (n2d 540)))
(bind '((sf_at sf_drift & & sf_station & & & sf_coming &ignore)) buoys)
(assert-eq "it is the cluster's" 0 sf_station)
(assert-true "it is coming" (> sf_coming 0))
(assert-true "past where buoys are drawn" (out-of-sight? sf_at sf_eye +rock_far))
(assert-true "on its way to the cluster"
	(> (nums-dot sf_drift (way-from-eye (first (first rocks)) sf_at)) +double_0))

;a buoy gone nuclear: each rock in its core struck as a missile strikes,
;each as hard as breaks it; the small ones shattered, the big one broken once,
;its hits over let go of, its pieces of its cluster; one outside as it was
(setq rocks (list (sf-rock 500 500 500 0 0 0 40) (sf-rock 540 500 500 0 0 0 6) (sf-rock 500 560 500 0 0 0 8)
		(sf-rock 720 500 500 0 0 0 6))
	clusters (list (list 0 1 2)) rock_hits (fill (nums) 4 0) rock_parting (fill (nums) 4 0) rock_start (fill (nums) 4 1))
(defq sf_eye (doubles +sf_500 +sf_500 +sf_400) +sf_was_big (n2d 40)
	sf_core (rocks-in-core (doubles +sf_500 +sf_500 +sf_500)) sf_broke (rocks-damage (progn (rocks-world) sf_core) sf_eye +sf_300))
(assert-true "its core, the three in it, the smallest first" (eql (str (map (const first) sf_core)) "(1 2 0)"))
(assert-true "each in it struck as hard as breaks it" (eql (str (map (const second) sf_core)) "(1 1 4)"))
(assert-true "the two small ones shattered" (>= (length (filter (# (eql (second %0) :shatter)) sf_broke)) 2))
(assert-eq "the big one broken, once" 1 (length (filter (# (eql (second %0) :split)) sf_broke)))
(assert-true "its pieces not broken again, each the next size down"
	(every (# (> (third (elem-get rocks %0)) (* +sf_was_big (pow +double_1/3 (const (/ +double_1 +double_3))) +double_1/2))) (first clusters)))
(assert-true "nothing as big as it was" (every (# (< (third %0) +sf_was_big)) rocks))
(assert-true "its pieces of its cluster" (nempty? (first clusters)))
(assert-true "its pieces the two shattered first, borrowed back"
	(and (find 1 (first clusters)) (find 2 (first clusters))))
(assert-true "the one outside its core where it was" (= (sf-x (elem-get rocks 3)) (const (n2d 720))))

;spin held: a small rock no faster than +spin_most, a big one no faster
;than its surface going round at +rim_most; a nuke's blast calms it
(setq rocks (list (sf-rock 500 500 500 0 0 0 4) (sf-rock 700 500 500 0 0 0 48)) rock_parting (fill (nums) 2 0) rock_start (fill (nums) 2 1))
(defun sf-w (rock) (sqrt (nums-dot (slice (elem-get rock +asteroid_spin) +whirl_rate_first +whirl_turn_first) (slice (elem-get rock +asteroid_spin) +whirl_rate_first +whirl_turn_first))))
(rock-spin 0 (const (n2d 50)) +double_0 +double_0)
(rock-spin 1 (const (n2d 50)) +double_0 +double_0)
(assert-true "a small rock's spin held to the most" (< (abs (- (sf-w (first rocks)) +spin_most)) +sf_0_001))
(assert-true "a big one's to its surface's most" (< (abs (- (sf-w (second rocks)) (/ +rim_most (const (n2d 48))))) +sf_0_001))
(defq sf_was (sf-w (first rocks)))
(rocks-blast (doubles +sf_900 +sf_500 +sf_500) +double_0 +sf_1000 +sf_100 +sf_100 :t)
(assert-true "a blast out of reach leaves it" (= (sf-w (first rocks)) sf_was))
(rocks-blast (doubles (const (n2d 530)) +sf_500 +sf_500) +double_0 +sf_1000 +sf_100 +double_1 :t)
(assert-true "a nuke's blast in reach calms it" (< (sf-w (first rocks)) (* sf_was +double_1/2)))

;broken by missiles: a rock after as many hits as its size says, into
;pieces of the next size down, rocks brought from out of sight for them,
;the count kept, it sent out of sight a small rock; the smallest shattered
;and sent out of sight; a
;and no rock of a cluster special: its biggest broken as any other, its
;pieces of the cluster
(defq sf_eye (doubles +sf_500 +sf_500 +sf_500) sf_far +sf_300 sf_beside (const (n2d 40)) sf_was +sf_20
	sf_near (lambda (a b) (field-apart a b)))
(setq rocks (list (sf-rock 500 500 500 0 0 0 20) (sf-rock 100 100 100 0 0 0 6) (sf-rock 900 900 100 0 0 0 7)
		(sf-rock 150 900 900 0 0 0 4.5) (sf-rock 520 500 500 0 0 0 30))
	clusters (list (list 4)) rock_hits (fill (nums) 5 0) rock_parting (fill (nums) 5 0) rock_start (fill (nums) 5 1))
(defq sf_world (rocks-world))
(defun sf-hit (i)
	;a missile's one hit on rock i, how it broke, :nil if not
	(if (defq broke (rocks-damage (list (list i 1)) sf_eye sf_far)) (second (first broke))))
(assert-eq "the smallest shattered at a hit" :shatter (sf-hit 3))
(assert-true "and sent out of sight" (> (sf_near (first (elem-get rocks 3)) sf_eye) sf_far))
(assert-eq "one hit of two, not broken" :nil (sf-hit 0))
(assert-eq "the second, broken" :split (sf-hit 0))
(assert-true "it given back to the pool of rocks out of sight" (find 0 rock_pool))
(assert-true "the pool of these rocks" (eql rock_pool_of rocks))
(assert-eq "as many rocks as before" 5 (length rocks))
(assert-true "it sent out of sight" (> (sf_near (first (first rocks)) sf_eye) sf_far))
(assert-true "and made a small rock, so the field keeps its sizes" (<= (third (first rocks)) +sf_20))
(assert-true "its pieces brought from out of sight to where it was, the next size down"
	(some (lambda (r) (and (< (sf_near (first r) sf_eye) sf_beside) (< (third r) sf_was))) rocks))
(defq sf_split :nil sf_tries 12)
(while (and (not sf_split) (> (-- sf_tries) 0))
	(setq sf_split (eql :split (sf-hit 4))))
(assert-true "a cluster's biggest rock broken as any other" sf_split)
(assert-true "it gone from the cluster, its pieces of it"
	(and (not (find 4 (first clusters))) (nempty? (first clusters))))

;a nuke at a cluster whose rocks missiles have broken below what pulls:
;all of it shattered, the cluster left empty,
;and every reader of the clusters passes over it, a cluster refreshed, a
;buoy brought, one put on station again; all out of sight of an eye no
;distance off
(setq rocks (list (sf-rock 500 500 500 0 0 0 7) (sf-rock 540 500 500 0 0 0 6)
		(sf-rock 100 100 100 0 0 0 30) (sf-rock 140 100 100 0 0 0 5))
	clusters (list (list 0 1) (list 2 3)) rock_hits (fill (nums) 4 0) rock_parting (fill (nums) 4 0) rock_start (fill (nums) 4 1)
	buoys (list (list (doubles (const (n2d 560)) +sf_500 +sf_500) (doubles +double_0 +double_0 +double_0) +double_0
		(cat +buoy_green) 0 +calm_looks 0 0 0 (doubles +double_0 +double_0 +double_0))))
(defq sf_eye (doubles +sf_500 +sf_500 +sf_400))
(rocks-world)
(rocks-damage (rocks-in-core (doubles +sf_500 +sf_500 +sf_500)) sf_eye +sf_300)
(assert-true "a nuke can leave a cluster empty" (empty? (first clusters)))
(assert-true "and the clusters are read past it"
	(progn (clusters-summarise) (times 20 (clusters-refresh sf_eye +double_0)) (buoys-bring sf_eye +double_0)
		(buoys-restation sf_eye +double_0) :t))

;a cluster is its rocks, no one of them special: its middle the middle of
;their mass, its velocity theirs, round the field
(setq rocks (list (sf-rock 990 500 500 2 0 0 10) (sf-rock 10 500 500 0 0 0 10)))
(bind '(sf_mid sf_vel &ignore) (cluster-mass (list 0 1)))
(assert-true "the middle of its mass, round the field" (< (abs (first (way-from-eye sf_mid (doubles +double_0 +double_0 +double_0)))) +sf_0_001))
(assert-true "the velocity of its mass" (= (first sf_vel) +double_1))

;two clusters whose middles meet made one, their buoys kept, up to as many
;as may share; one far off left as it was
(defq +sf_buoy_y (n2d 520) +sf_buoy_z (n2d 500))
(defun sf-buoy (x station)
	(list (doubles (n2d x) +sf_buoy_y +sf_buoy_z) (doubles +double_0 +double_0 +double_0) +double_0
		(cat +buoy_green) station 0 0 0 0 (doubles +double_0 +double_0 +double_0)))
(setq rocks (list (sf-rock 500 500 500 0 0 0 30) (sf-rock 510 500 500 0 0 0 8) (sf-rock 505 510 500 0 0 0 8)
		(sf-rock 100 100 100 0 0 0 30))
	clusters (list (list 0) (list 1 2) (list 3)) buoys (list (sf-buoy 560 0) (sf-buoy 440 1)) buoy_turns (list))
(clusters-summarise)
(clusters-merge)
(assert-true "the two made one" (and (= (length (first clusters)) 3) (empty? (second clusters))))
(assert-true "the far one as it was" (eql (third clusters) '(3)))
(assert-true "both buoys of the one made" (every (# (eql (elem-get %0 4) 0)) buoys))
;a heap flung wide, its middle near another's but not run into it: as it
;was, however far it reaches
(setq rocks (list (sf-rock 200 500 500 0 0 0 8) (sf-rock 800 500 500 0 0 0 8) (sf-rock 550 500 500 0 0 0 8)
		(sf-rock 850 500 500 0 0 0 8))
	clusters (list (list 0 1) (list 2 3)) buoys (list) buoy_turns (list))
(clusters-summarise)
(clusters-merge)
(assert-true "a heap flung wide not made one with another" (= (length (first clusters)) 2))

;a buoy of no cluster, knocked, comes to rest, not coasting on
(setq rocks (list (sf-rock 100 100 100 0 0 0 8)) clusters (list) buoys (list (sf-buoy 560 :nil)) buoy_turns (list))
(clusters-summarise)
(. (field-mover) :push 1 (doubles +double_10 +double_0 +double_0))
(buoy-follow 0)
(times 120 (rocks-move +frame_dt))
(assert-true "a buoy of no cluster comes to rest" (< (first (. (field-mover) :vel 1)) +double_5))

;a buoy whose cluster is too small to hold its interest, seen, flies off
;to a cluster with rocks enough and none, seen to go
(setq rocks (list (sf-rock 500 500 500 0 0 0 30) (sf-rock 250 500 500 0 0 0 30) (sf-rock 270 500 500 0 0 0 8)
		(sf-rock 250 520 500 0 0 0 8))
	clusters (list (list 0) (list 1 2 3)) buoys (list (sf-buoy 560 0)) buoy_turns (list))
(clusters-summarise)
(buoys-restation (doubles (const (n2d 560)) +sf_500 +sf_500) +sf_300)
(bind '((& sf_drift & & sf_station & & & sf_coming &ignore)) buoys)
(assert-eq "it lost interest, its station the one with rocks enough" 1 sf_station)
(assert-true "and flies off to it, seen" (> sf_coming 0))
(assert-true "going its way" (< (first sf_drift) +double_0))

;a cluster left empty sent out again, by chance, out of sight: rocks
;borrowed from out of sight, one made big and able to pull, the rest in
;orbit round it
(setq rocks (map (lambda (i) (sf-rock (+ 100 (* i 20)) 100 100 0 0 0 8)) '(0 1 2 3 4 5 6 7 8 9 10 11))
	clusters (list (list) (list 11)) rock_hits (fill (nums) 12 0) rock_parting (fill (nums) 12 0) rock_start (fill (nums) 12 1)
	buoys (list) buoy_turns (list))
(defq sf_rw (rocks-world) sf_tries 400 +sf_seen_from (doubles (n2d 900) (n2d 900) (n2d 900)) +sf_seen (n2d 200)
	+sf_big (n2d 35))
(while (and (empty? (first clusters)) (> (-- sf_tries) 0))
	(clusters-reseed +sf_seen_from +sf_seen))
(defq sf_new (first clusters))
(assert-true "sent out again, rocks enough for a buoy, three" (>= (length sf_new) 3))
(assert-true "one of them made big" (some (# (>= (third (elem-get rocks %0)) +sf_big)) sf_new))
(assert-true "and able to pull"
	(some (lambda (i) (some (# (. sf_rw :sensor? %0)) (. sf_rw :bodies i))) sf_new))
(assert-true "out of sight" (every (# (out-of-sight? (first (elem-get rocks %0)) +sf_seen_from +sf_seen)) sf_new))

;a cluster kept the heap round its middle: a rock of it flung far off no
;more of it, a loose rock come near one of it
(setq rocks (list (sf-rock 500 500 500 0 0 0 30) (sf-rock 520 500 500 0 0 0 8) (sf-rock 500 520 500 0 0 0 8)
		(sf-rock 900 500 500 0 0 0 8) (sf-rock 560 500 500 0 0 0 8))
	clusters (list (list 0 1 2 3)) buoys (list) buoy_turns (list))
(times 10 (clusters-summarise) (clusters-tend))
(assert-true "a rock flung far off left its cluster" (not (find 3 (first clusters))))
(assert-true "a loose rock come near joined it" (find 4 (first clusters)))
(assert-true "the rest kept" (every (# (find %0 (first clusters))) '(0 1 2)))

;a buoy's cluster too hazardous, its mass by its count: one look nearer
;going nuclear for a cluster of many big rocks, none for many small ones
(defq sf_small (map (lambda (i) (sf-rock (+ 480 i) 500 500 0 0 0 8)) '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19))
	sf_big (map (lambda (i) (sf-rock (+ 480 (* i 10)) 600 500 0 0 0 70)) '(0 1 2 3 4 5 6 7 8 9 10 11)))
(setq rocks (cat sf_small sf_big)
	clusters (list (map (# (+ %0 0)) '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19)) (list 20 21 22 23 24 25 26 27 28 29 30 31))
	buoys (list (sf-buoy 500 0) (sf-buoy 500 1)) buoy_turns (list))
(clusters-summarise)
(buoy-look 0)
(buoy-look 1)
(assert-eq "twenty small rocks, not big enough" 0 (elem-get (first buoys) 6))
(assert-eq "twelve big ones, big enough" 1 (elem-get (second buoys) 6))

;a cluster keeps its account, and a buoy on station is drawn to the
;velocity in it, the same doubles, so as the cluster's going changes the
;buoy follows, nothing worked out for itself
(setq rocks (list (sf-rock 500 500 500 2 0 0 30) (sf-rock 520 500 500 2 0 0 8) (sf-rock 500 520 500 2 0 0 8))
	clusters (list (list 0 1 2)) buoys (list (sf-buoy 560 0)) buoy_turns (list))
(clusters-summarise)
(defq sf_m (field-mover) sf_flow (elem-get (get :flows sf_m) 3))
(assert-true "drawn to its cluster's own velocity" (eql sf_flow (second (cluster-of 0))))
(each (# (elem-set (second (elem-get rocks %0)) 0 +double_5)) '(0 1 2))
(clusters-summarise)
(assert-true "kept as it changes" (= (first sf_flow) +double_5))
(assert-true "its account's bulk as big as one rock of all its mass" (< (const (n2d 30.3)) (third (cluster-of 0)) (const (n2d 30.4))))
(assert-true "its hazard its bulk by the root of its count" (< (const (n2d 52.5)) (elem-get (cluster-of 0) 4) (const (n2d 52.7))))

;a heap shot to pieces: its mass the same, its hazard the more
(setq rocks (list (sf-rock 500 500 500 0 0 0 40) (sf-rock 100 100 100 0 0 0 6) (sf-rock 900 900 100 0 0 0 7)
		(sf-rock 150 900 900 0 0 0 5))
	clusters (list (list 0)) rock_hits (fill (nums) 4 0) rock_parting (fill (nums) 4 0) rock_start (fill (nums) 4 1))
(defq sf_world (rocks-world) sf_eye (doubles +sf_500 +sf_500 +sf_500) sf_far +sf_300)
(clusters-summarise)
(defq sf_was_hazard (elem-get (cluster-of 0) 4) sf_was_bulk (third (cluster-of 0)))
(times 4 (sf-hit 0))
(clusters-summarise)
(assert-true "shot to pieces, its mass the same" (< (abs (- (third (cluster-of 0)) sf_was_bulk)) (const (n2d 0.01))))
(assert-true "and the more hazardous" (> (elem-get (cluster-of 0) 4) sf_was_hazard))

;a rock broken, sent away and made again, a size of the range it began in:
;a cluster's big rock big again, so the field keeps its mass
(setq rocks (list (sf-rock 500 500 500 0 0 0 9) (sf-rock 100 100 100 0 0 0 6) (sf-rock 900 900 100 0 0 0 7))
	clusters (list (list 0)) rock_hits (fill (nums) 3 0) rock_parting (fill (nums) 3 0) rock_start (nums 0 1 1))
(defq sf_world (rocks-world))
(sf-hit 0)
(assert-true "a big rock's start, big again" (<= (const (n2d 35)) (third (first rocks)) (const (n2d 60))))

;a kind of rock's mesh come, its shape a box: each rock of it a box in the
;world, held turned as it tumbles, and the field goes on with them
(setq rocks (make-rocks))
(defq sf_world (rocks-world) sf_fit (quat-axis-angle (doubles +double_0 +double_1 +double_0) (const (n2d 0.3)))
	sf_kind (elem-get (first rocks) +asteroid_kind)
	sf_shape (list (doubles +double_0 +double_0 +double_0) sf_fit (list :box +double_1 (const (n2d 0.6)) +sf_0_8)))
(rocks-shaped sf_kind sf_shape +double_1)
(defq sf_bodies (filter (# (not (. sf_world :sensor? %0))) (. sf_world :bodies 0)))
(assert-true "a rock of the kind a box, its size" (eql (str (. sf_world :bound (first sf_bodies)))
	(str (list :box (* +double_1 (third (first rocks))) (* (const (n2d 0.6)) (third (first rocks))) (* +sf_0_8 (third (first rocks)))))))
(assert-eq "each of the kind held" (length (filter (# (= (elem-get %0 3) sf_kind)) rocks)) (length (get :held sf_world)))
(times 30 (rocks-move +frame_dt) (. sf_world :refile) (rocks-collide +frame_dt))
(assert-true "the field goes on, the boxes turned as their rocks tumble"
	(eql (str (. sf_world :turned (first sf_bodies))) (str (quat-mul (slice (elem-get (first rocks) +asteroid_spin) +whirl_turn_first +whirl_size) sf_fit))))

;a rock's model matrix made in one, as the three made and multiplied
(import "lib/math/matrix.inc")
(defq sf_spin (cat (doubles +double_0 +double_0 +double_0) (quat-axis-angle (doubles +double_1 +double_1 +double_0) (const (n2d 0.7)))))
(assert-true "a rock's model matrix, as the three of it multiplied"
	(< (reduce max (map (# (abs (- %0 %1)))
			(quat-model (slice sf_spin +whirl_turn_first +whirl_size) +double_7 +double_10 +sf_20 (const (n2d 30)))
			(mat4x4-mul (mat4x4-translate +double_10 +sf_20 (const (n2d 30)))
				(mat4x4-mul (quat-mat4x4 (slice sf_spin +whirl_turn_first +whirl_size)) (mat4x4-scale +double_7 +double_7 +double_7))))
		+double_0) (const (/ +double_1 (n2d 1000000)))))
