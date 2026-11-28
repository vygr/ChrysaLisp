(report-header "Math: the Space demo's field of rocks, how they meet, the way through them, and the buoys")

(import "apps/demos/space/field.inc")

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
	(defq part 0 world (rocks-world) dt +frame_dt)
	(times frames
		(rocks-move dt)
		(if (= part 0) (. world :refile))
		(rocks-collide dt world)
		(setq part (% (inc part) +meet_parts))))

(defun sf-x (rock) (elem-get (first rock) 0))
(defun sf-vx (rock) (elem-get (second rock) 0))

;the box goes on every way, the shortest way across it
(assert-true "a way across the box, the shortest" (= (near-way (n2d 900)) (n2d -100)))
(assert-true "and the other way" (= (near-way (n2d -700)) (n2d 300)))
(assert-true "a short way as it is" (= (near-way (n2d 120)) (n2d 120)))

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
(defq sf_before (+ (* (n2d 1000) (sf-vx (first rocks))) (* (n2d 8000) (sf-vx (second rocks)))))
(sf-run 400)
(defq sf_after (+ (* (n2d 1000) (sf-vx (first rocks))) (* (n2d 8000) (sf-vx (second rocks)))))
(assert-true "they meet and part, not through each other" (< (sf-x (first rocks)) (sf-x (second rocks))))
(assert-true "the small one thrown back" (< (sf-vx (first rocks)) +double_0))
(assert-true "little rebound, a crunch: they part slower than they met"
	(< (- (sf-vx (second rocks)) (sf-vx (first rocks))) (n2d 3)))
(assert-true "what moves of them kept, to a part in a hundred"
	(< (abs (- sf_after sf_before)) (* (abs sf_before) (n2d 0.01))))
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
(assert-true "open ahead and a gap to the right, the tour guide goes for the gap" (> (first (sf-way :t)) (n2d 0.2)))
(assert-true "and the mouse's way, the safest near the pointer, stays straight" (sf-straight? (sf-way :nil)))

;a buoy: red with a rock close by, green with none
(setq rocks (list (sf-rock 100 100 100 0 0 0 10)))
(setq buoys (list (list (doubles (n2d 100) (n2d 100) (n2d 108)) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0))
	(list (doubles (n2d 600) (n2d 600) (n2d 600)) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0))))
(buoy-look 0)
(buoy-look 1)
(assert-true "a buoy by a rock reads danger" (> (third (first buoys)) (n2d 0.8)))
(assert-true "not jumped out of it" (= (third (first (first buoys))) (n2d 108)))
(setq buoy_turns (list (doubles +double_1 +double_0 +double_0 +double_0) (doubles +double_1 +double_0 +double_0 +double_0)))
(defq sf_bw (rocks-world))
(buoys-shaped sf_bw (list (doubles +double_0 +double_0 +double_0) :nil (list :box +double_1/2 +double_1 +double_1/2)) +double_1 +double_0)
(assert-true "a buoy a body in the world, a box, after the rocks" (eql (first (. sf_bw :bound (first (. sf_bw :bodies 1)))) :box))
(times 30 (rocks-move (n2d 0.0166)) (. sf_bw :refile) (rocks-collide (n2d 0.0166) sf_bw))
(defq sf_buoy_off (- (third (first (first buoys))) (n2d 108)) sf_rock_off (- (n2d 100) (third (first (first rocks)))))
(assert-true "but they part over the frames, by the world and the field's mover" (> (+ sf_buoy_off sf_rock_off) (n2d 1.4)))
(assert-true "the rock the more, the buoy as heavy as a big rock" (> sf_rock_off (* (n2d 10) (abs sf_buoy_off))))
(assert-true "one in open space reads none" (= (third (second buoys)) +double_0))

;the dust of space: a rock blasted away slowed to its cruise, one
;drifting slower than it not slowed at all
(setq rocks (list (sf-rock 100 100 100 40 0 0 10) (sf-rock 600 600 600 0 2 0 10)) buoys (list) buoy_turns (list))
(times 1200 (rocks-move (n2d 0.0166)))
(assert-true "a rock blasted away down to its cruise in time"
	(< (n2d 12) (first (. (field-mover) :velocity 0)) (n2d 12.1)))
(assert-true "one drifting slower than its cruise as it was" (eql (. (field-mover) :velocity 1) (doubles +double_0 +double_2 +double_0)))

;a buoy's gravity: a small rock off in its reach, too small to pull, drawn
;in toward it
(setq rocks (list (sf-rock 100 100 200 0 0 0 10)))
(setq buoys (list (list (doubles (n2d 100) (n2d 100) (n2d 108)) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0)))
	buoy_turns (list (doubles +double_1 +double_0 +double_0 +double_0)))
(defq sf_gw (rocks-world))
(buoys-shaped sf_gw (list (doubles +double_0 +double_0 +double_0) :nil (list :box +double_1/2 +double_1 +double_1/2)) +double_1 +double_0)
(times 80 (rocks-move (n2d 0.0166)) (. sf_gw :refile) (rocks-collide (n2d 0.0166) sf_gw))
(assert-true "a rock in a buoy's reach drawn toward it" (< (third (. (field-mover) :velocity 0)) +double_0))

;a blast: its front throws the rocks it goes over out from it, a small
;one faster than a big one, and leaves one out of its reach as it was
(setq rocks (list (sf-rock 520 500 500 0 0 0 5) (sf-rock 480 500 500 0 0 0 40) (sf-rock 800 500 500 0 0 0 5)))
(assert-eq "its front not yet at them, none moved" 0 (rocks-blast (n2d 500) (n2d 500) (n2d 500) +double_0 +double_10))
(assert-eq "its front gone over them, those in its reach moved" 2
	(rocks-blast (n2d 500) (n2d 500) (n2d 500) (n2d 10) (n2d 400)))
(assert-true "out from it" (and (> (sf-vx (first rocks)) +double_0) (< (sf-vx (second rocks)) +double_0)))
(assert-true "a small one faster than a big one" (> (sf-vx (first rocks)) (* (n2d 4) (abs (sf-vx (second rocks))))))
(assert-true "one out of its reach as it was" (= (sf-vx (third rocks)) +double_0))
(assert-true "a place in a rock is in it" (eql (rock-at (n2d 522) (n2d 500) (n2d 500)) (first rocks)))
(assert-true "and one between is not" (not (rock-at (n2d 650) (n2d 500) (n2d 500))))
(setq rocks (list (sf-rock 505 500 500 0 0 0 2) (sf-rock 505 500 500 0 0 0 2)))
(rocks-blast (n2d 500) (n2d 500) (n2d 500) +double_0 (n2d 400))
(assert-true "a missile's kicks a small rock close by no faster than its most"
	(< (sf-vx (first rocks)) (+ +blast_kick_most (n2d 0.001))))
(setq rocks (list (sf-rock 505 500 500 0 0 0 2)))
(rocks-blast (n2d 500) (n2d 500) (n2d 500) +double_0 (n2d 400) (n2d 360) (n2d 1200) :t)
(assert-true "a nuke's as hard as it may" (> (sf-vx (first rocks)) (* +double_4 +blast_kick_most)))

;tumbling: a rock struck off its middle spins about the way across where
;it was struck and the way the strike went, one struck through its middle
;not at all; and it turns, its quaternion staying of length 1
(defun sf-spin (rock) (slice (elem-get rock 4) 0 3))
(setq rocks (list (sf-rock 500 500 500 0 0 0 10) (sf-rock 700 500 500 0 0 0 10)))
(rock-strike (first rocks) (n2d 500) (n2d 504) (n2d 491) (doubles +double_0 +double_0 +double_1))
(bind '(wx wy wz) (sf-spin (first rocks)))
(assert-true "struck above its middle going along z, it spins about x" (and (> wx (n2d 0.1)) (= wy +double_0) (= wz +double_0)))
(rock-strike (second rocks) (n2d 700) (n2d 500) (n2d 491) (doubles +double_0 +double_0 +double_1))
(assert-true "struck through its middle, not at all" (every (# (= %0 +double_0)) (sf-spin (second rocks))))
(times 120 (rocks-move (n2d 0.0166)))
(bind '(& & & qw qx qy qz) (elem-get (first rocks) 4))
(assert-true "it has turned, about x" (and (< qw (n2d 0.99)) (> (abs qx) (n2d 0.1)) (< (abs qy) (n2d 0.001))))
(assert-true "its quaternion of length 1" (< (abs (- (+ (* qw qw) (* qx qx) (* qy qy) (* qz qz)) +double_1)) (const (/ +double_1 (n2d 1000000)))))
(assert-true "the matrix of it turns up about x" (< (abs (elem-get (rock-turned (elem-get (first rocks) 4)) 4)) (n2d 0.001)))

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
	sf_near_at (cat (first sf_near)) sf_eye (nums-add (first sf_near) (doubles (n2d 3) +double_0 +double_0))
	sf_others (map! (# (cat (first (elem-get rocks %0)))) (list sf_members) 2 -1))
(cluster-again sf_members sf_eye (n2d 60))
(assert-true "the one by the eye where it was" (eql (first sf_near) sf_near_at))
(assert-true "some of the others put in orbit again"
	(some (lambda (was) (not (eql (first (elem-get rocks (elem-get sf_members (+ (!) 2)))) was))) sf_others))

;a buoy's colour eased to its hazard's: calm at a swarm green, calm in open
;space ice blue
(setq buoys (list (list (doubles (n2d 100) (n2d 100) (n2d 100)) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_red) 0 0 0 0 0 (doubles +double_0 +double_0 +double_0))
	(list (doubles (n2d 600) (n2d 600) (n2d 600)) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_red) :nil 0 0 0 0 (doubles +double_0 +double_0 +double_0))))
(times 300 (buoys-move (n2d 0.0166)))
(defun sf-near (a b) (every (# (< (abs (- %0 %1)) +near_enough)) a b))
(assert-true "calm at a swarm, green" (sf-near (elem-get (first buoys) 3) +buoy_green))
(assert-true "calm in open space, ice blue" (sf-near (elem-get (second buoys) 3) +buoy_blue))
;a cluster in sight with no buoy, a big rock left alone: too few rocks
;to hold a buoy's interest, none brought to it
(setq rocks (list (sf-rock 500 500 200 0 0 0 30)) clusters (list (list 0))
	buoys (list (list (doubles (n2d 100) (n2d 100) (n2d 900)) (doubles +double_0 +double_0 +double_0)
		+double_0 (cat +buoy_green) 7 +calm_looks 0 0 0 (doubles +double_0 +double_0 +double_0))))
(defq sf_eye (doubles (n2d 500) (n2d 500) (n2d 500)))
(buoys-bring sf_eye (n2d 540))
(assert-eq "a big rock alone brought no buoy" 7 (elem-get (first buoys) 4))
;one with rocks enough brought one, from a swarm gone calm out of sight:
;put out past where buoys are drawn, and on its way in to it
(setq rocks (list (sf-rock 500 500 200 0 0 0 30) (sf-rock 540 500 200 0 0 0 5) (sf-rock 460 500 200 0 0 0 5))
	clusters (list (list 0 1 2)))
(buoys-bring sf_eye (n2d 540))
(bind '((sf_at sf_drift & & sf_station & & & sf_coming &ignore)) buoys)
(assert-eq "it is the cluster's" 0 sf_station)
(assert-true "it is coming" (> sf_coming 0))
(assert-true "past where buoys are drawn" (out-of-sight? sf_at sf_eye +rock_far))
(assert-true "on its way to the cluster"
	(> (nums-dot sf_drift (way-from-eye (first (first rocks)) sf_at)) +double_0))

;a buoy gone nuclear: the small rocks in its core shattered and sent out of
;sight, no more of their cluster; a big one left; one outside as it was
(setq rocks (list (sf-rock 500 500 500 0 0 0 40) (sf-rock 540 500 500 0 0 0 6) (sf-rock 500 560 500 0 0 0 8)
		(sf-rock 800 500 500 0 0 0 6))
	clusters (list (list 0 1 2)))
(defq sf_eye (doubles (n2d 500) (n2d 500) (n2d 400)) sf_shattered (rocks-nuke (n2d 500) (n2d 500) (n2d 500) sf_eye (n2d 300)))
(assert-eq "the two small ones in its core shattered" 2 (length sf_shattered))
(assert-true "and gone out of sight" (every (# (out-of-sight? (first (elem-get rocks %0)) sf_eye +sight_far)) '(1 2)))
(assert-true "no more of their cluster" (eql (first clusters) '(0)))
(assert-true "the big one where it was" (= (sf-x (first rocks)) (n2d 500)))
(assert-true "the one outside its core where it was" (= (sf-x (elem-get rocks 3)) (n2d 800)))

;spin held: a small rock no faster than +spin_most, a big one no faster
;than its surface going round at +rim_most; a nuke's blast calms it
(setq rocks (list (sf-rock 500 500 500 0 0 0 4) (sf-rock 700 500 500 0 0 0 48)))
(defun sf-w (rock) (sqrt (nums-dot (slice (elem-get rock 4) 0 3) (slice (elem-get rock 4) 0 3))))
(rock-spin 0 (n2d 50) +double_0 +double_0)
(rock-spin 1 (n2d 50) +double_0 +double_0)
(assert-true "a small rock's spin held to the most" (< (abs (- (sf-w (first rocks)) +spin_most)) (const (n2d 0.001))))
(assert-true "a big one's to its surface's most" (< (abs (- (sf-w (second rocks)) (/ +rim_most (n2d 48)))) (const (n2d 0.001))))
(defq sf_was (sf-w (first rocks)))
(rocks-blast (n2d 900) (n2d 500) (n2d 500) +double_0 (n2d 1000) (n2d 100) (n2d 100) :t)
(assert-true "a blast out of reach leaves it" (= (sf-w (first rocks)) sf_was))
(rocks-blast (n2d 530) (n2d 500) (n2d 500) +double_0 (n2d 1000) (n2d 100) (n2d 1) :t)
(assert-true "a nuke's blast in reach calms it" (< (sf-w (first rocks)) (* sf_was +double_1/2)))

;broken by missiles: a rock after as many hits as its size says, into
;pieces of the next size down, rocks brought from out of sight for them,
;the count kept, it sent out of sight a small rock; the smallest shattered
;and sent out of sight; a
;cluster's big rock never broken smaller than its least
(defq sf_eye (doubles (n2d 500) (n2d 500) (n2d 500)) sf_far (n2d 300) sf_beside (n2d 40) sf_was (n2d 20)
	sf_near (lambda (a b) (sqrt (+ (* (near-way (- (first a) (first b))) (near-way (- (first a) (first b))))
		(* (near-way (- (second a) (second b))) (near-way (- (second a) (second b))))
		(* (near-way (- (third a) (third b))) (near-way (- (third a) (third b))))))))
(setq rocks (list (sf-rock 500 500 500 0 0 0 20) (sf-rock 100 100 100 0 0 0 6) (sf-rock 900 900 100 0 0 0 7)
		(sf-rock 150 900 900 0 0 0 4.5) (sf-rock 520 500 500 0 0 0 30))
	clusters (list (list 4)) rock_hits (fill (nums) 5 0) rock_parting (fill (nums) 5 0))
(defq sf_world (rocks-world))
(assert-eq "the smallest shattered at a hit" :shatter (rocks-hit (elem-get rocks 3) sf_world sf_eye sf_far))
(assert-true "and sent out of sight" (> (sf_near (first (elem-get rocks 3)) sf_eye) sf_far))
(assert-eq "one hit of two, not broken" :nil (rocks-hit (first rocks) sf_world sf_eye sf_far))
(assert-eq "the second, broken" :split (rocks-hit (first rocks) sf_world sf_eye sf_far))
(assert-eq "as many rocks as before" 5 (length rocks))
(assert-true "it sent out of sight" (> (sf_near (first (first rocks)) sf_eye) sf_far))
(assert-true "and made a small rock, so the field keeps its sizes" (<= (third (first rocks)) (n2d 20)))
(assert-true "its pieces brought from out of sight to where it was, the next size down"
	(some (lambda (r) (and (< (sf_near (first r) sf_eye) sf_beside) (< (third r) sf_was))) rocks))
(times 12 (rocks-hit (elem-get rocks 4) sf_world sf_eye sf_far))
(assert-true "a cluster's big rock no smaller than its least" (>= (third (elem-get rocks 4)) (n2d 20)))

;a nuke at a cluster whose big rock missiles have broken below what pulls,
;+core_least to +pull_least: all of it shattered, the cluster left empty,
;and every reader of the clusters passes over it, a cluster refreshed, a
;buoy brought, one put on station again; all out of sight of an eye no
;distance off
(setq rocks (list (sf-rock 500 500 500 0 0 0 22) (sf-rock 540 500 500 0 0 0 6)
		(sf-rock 100 100 100 0 0 0 30) (sf-rock 140 100 100 0 0 0 5))
	clusters (list (list 0 1) (list 2 3)) rock_hits (fill (nums) 4 0) rock_parting (fill (nums) 4 0)
	buoys (list (list (doubles (n2d 560) (n2d 500) (n2d 500)) (doubles +double_0 +double_0 +double_0) +double_0
		(cat +buoy_green) 0 +calm_looks 0 0 0 (doubles +double_0 +double_0 +double_0))))
(defq sf_eye (doubles (n2d 500) (n2d 500) (n2d 400)))
(rocks-nuke (n2d 500) (n2d 500) (n2d 500) sf_eye (n2d 300))
(assert-true "a nuke can leave a cluster empty" (empty? (first clusters)))
(assert-true "and the clusters are read past it"
	(progn (times 20 (clusters-refresh sf_eye +double_0)) (buoys-bring sf_eye +double_0)
		(buoys-restation sf_eye +double_0) :t))

;a kind of rock's mesh come, its shape a box: each rock of it a box in the
;world, held turned as it tumbles, and the field goes on with them
(setq rocks (make-rocks))
(defq sf_world (rocks-world) sf_fit (quat-axis-angle (doubles +double_0 +double_1 +double_0) (n2d 0.3))
	sf_kind (elem-get (first rocks) 3)
	sf_shape (list (doubles +double_0 +double_0 +double_0) sf_fit (list :box +double_1 (n2d 0.6) (n2d 0.8))))
(rocks-shaped sf_world sf_kind sf_shape +double_1)
(defq sf_bodies (filter (# (not (. sf_world :sensor? %0))) (. sf_world :bodies 0)))
(assert-true "a rock of the kind a box, its size" (eql (str (. sf_world :bound (first sf_bodies)))
	(str (list :box (* +double_1 (third (first rocks))) (* (n2d 0.6) (third (first rocks))) (* (n2d 0.8) (third (first rocks)))))))
(assert-eq "each of the kind held" (length (filter (# (= (elem-get %0 3) sf_kind)) rocks)) (length (get :held sf_world)))
(times 30 (rocks-move +frame_dt) (. sf_world :refile) (rocks-collide +frame_dt sf_world))
(assert-true "the field goes on, the boxes turned as their rocks tumble"
	(eql (str (. sf_world :turned (first sf_bodies))) (str (quat-mul (slice (elem-get (first rocks) 4) 3 7) sf_fit))))
