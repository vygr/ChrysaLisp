(import "lib/mesh/solid.inc")
(import "lib/mesh/check.inc")

;solids of the library: a hull of rings, its bevels told from its flats, and
;what is turned on a lathe
(defq sd_stride 8 sd_flat (doubles 1d) sd_edge (doubles 2d) sd_near 0.0001d
	sd_put (lambda (x h along) (doubles (n2d x) (n2d h) (n2d along))) sd_at (doubles 1d 2d 3d))

(defun sd-closed? (s)
	(bind '(open doubled) (mesh-edges (solid-verts s) sd_stride))
	(and (= open 0) (= doubled 0)))

;each triangle goes round the way its normal is, that is out of the middle, and
;of length 1
(defun sd-out? (s mid)
	(defq v (solid-verts s))
	(some! (lambda ()
			(defq at (* (!) 3 sd_stride) p (# (slice v (+ at (* %0 sd_stride)) (+ at (* %0 sd_stride) 3))) n (slice v (+ at 4) (+ at 7)) a (p 0)
				round (vec-cross-3d (nums-sub (p 1) a) (nums-sub (p 2) a)))
			(and (> (vec-dot round n) 0d) (> (vec-dot (nums-sub a mid) n) 0d) (< (abs (- (vec-length n) 1d)) sd_near)))
		'() :t 0 (/ (length v) (* 3 sd_stride))))

(defun sd-count (s what)
	(defq n 0)
	(each (# (if (= (last %0) what) (++ n))) (partition (solid-verts s) sd_stride))
	n)

(defq sd_rings '((-1.0 0.4 0.3 -0.2 0.2 0.1) (-0.8 0.5 0.4 -0.3 0.3 0.1) (0.8 0.5 0.4 -0.3 0.3 0.1) (1.0 0.4 0.3 -0.2 0.2 0.1))
	sd_plain (solid-make) sd_two (solid-make) sd_back (solid-make) sd_none (doubles 0d 0d 0d))
(solid-hull sd_plain sd_put sd_rings sd_flat)
(solid-hull sd_two sd_put sd_rings sd_flat sd_edge)
(solid-hull sd_back sd_put (reverse sd_rings) sd_flat sd_edge)
(assert-list-eq "a hull is closed, and faces out" '(:t :t) (list
	(if (sd-closed? sd_plain) :t)
	(if (sd-out? sd_plain sd_none) :t)))
(assert-true "either way its rings are given" (and (sd-closed? sd_back) (sd-out? sd_back sd_none)))
;its first length and its last, eight faces each, and four of the middle's
(assert-list-eq "with no edge all of it is the one, its bevels are told from its flats, and as many the other way" (list 0 (* 20 6) (* 20 6)) (list
	(sd-count sd_plain 2d)
	(sd-count sd_two 2d)
	(sd-count sd_back 2d)))
(assert-true "a corner of a bevel of the middle length is a cut one"
	(every (# (or (= (last %0) 1d) (> (abs (third %0)) 0.79d) (< (abs (first %0)) 0.51d))) (partition (solid-verts sd_two) sd_stride)))

;turned: a drum on each axis, sharp, and a dome, soft
(defq sd_drum (list (list 0d -1d) (list 1d -1d) (list 1d 1d sd_edge) (list 0.5d 2d) (list 0d 2d)))
(assert-list-eq "a drum on each axis is closed, faces out, is as long as its profile along its axis, and a length of its own is drawn as it says"
	'((:t :t :t 72) (:t :t :t 72) (:t :t :t 72)) (map (lambda (axis)
		(defq s (solid-make))
		(solid-turned s 12 axis sd_at sd_drum sd_flat)
		(bind '(lo hi) (solid-box s))
		(list (if (sd-closed? s) :t) (if (sd-out? s sd_at) :t) (and (= (elem-get lo axis) (- (elem-get sd_at axis) 1d)) (= (elem-get hi axis) (+ (elem-get sd_at axis) 2d)) :t) (sd-count s 2d))) '(0 1 2)))
(defq sd_ball (solid-make))
(solid-turned sd_ball 24 1 sd_none (map! (lambda ()
	(defq a (* (n2d (!)) (const (/ +double_pi 12d))))
	(list (if (find (!) '(0 12)) 0d (sin a)) (neg (cos a)))) '() 0 13) sd_flat :t)
(assert-list-eq "a ball is closed, soft, its normals are near those of a ball" '(:t :t) (list
	(if (sd-closed? sd_ball) :t)
	(if (every (# (> (vec-dot (slice %0 0 3) (slice %0 4 7)) 0.98d)) (partition (solid-verts sd_ball) sd_stride)) :t)))

;a skin, smooth: a ball of ovals along x, closed and out whichever way its
;rings are given or go round, its normals near a ball's; what draws it is
;found by the caller's own names, whatever the library's are
(defun sd-ovals (n back)
	(map! (lambda ()
		(defq a (* (n2d (inc (!))) (/ +double_pi (n2d (inc n)))) r (sin a))
		(solid-oval 16 (lambda (x h along) (doubles along h (if back (neg x) x))) (cos a) r (neg r) r 2d 2d)) '() 0 n))
(assert-list-eq "a skin of rings one way, the other way round, and back to front: closed, each of its fours asked for once and drawn as said, turned as its normals say, and smooth"
	'((:t 160 960 0 :t) (:t 160 960 0 :t) (:t 160 960 0 :t)) (map (lambda (rings)
		(defq s (solid-make) seen 0 m 2d)
		(solid-skin s rings (lambda (n p) (setq seen (inc seen)) (doubles m)) sd_flat sd_flat)
		(list (if (sd-closed? s) :t) seen (sd-count s 2d) (mesh-misturned (solid-verts s) sd_stride) (if (every (# (or (= (last %0) 1d) (> (vec-dot (vec-norm (slice %0 0 3)) (slice %0 4 7)) 0.95d))) (partition (solid-verts s) sd_stride)) :t)))
	(list (sd-ovals 11 :nil) (sd-ovals 11 :t) (reverse (sd-ovals 11 :nil)))))
(defq sd_ring (solid-oval 8 (const doubles) 5d 2d 1d 4d 2d 200d 10d))
(assert-list-eq "an oval starts at its top, in the middle of its side, and is nearly square where its power is high" '(:t :t) (list
	(if (every (# (< (abs (- %0 %1)) sd_near)) (first sd_ring) (doubles 10d 4d 5d)) :t)
	(if (every (# (< (abs (- %0 %1)) 0.02d)) (elem-get sd_ring 3) (doubles 12d 1d 5d)) :t)))

;bare, a corner has no 1 after its place; a box given is not grown after
(defq sd_bare (solid-make :t))
(solid-put sd_bare sd_at sd_at sd_flat)
(assert-list-eq "a corner of a bare solid" (cat sd_at sd_at sd_flat) (solid-verts sd_bare))
(defq sd_was (solid-box sd_bare))
(solid-put sd_bare sd_none sd_at sd_flat)
(assert-list-eq "a box is what it was when it was asked for, and the solid's has grown" (list sd_at sd_none) (list
	(first sd_was)
	(first (solid-box sd_bare))))

;the native they are all put in by
(defq sd_put_raw (ffi "lib/mesh/mesh_put") sd_v (doubles 7d) sd_lo (cat sd_at) sd_hi (cat sd_at) sd_empty (doubles))
(sd_put_raw sd_v sd_lo sd_hi sd_none sd_empty sd_empty sd_empty)
(assert-list-eq "a place alone, its box grown down, and not up" (list (cat (doubles 7d) sd_none) sd_none sd_at) (list
	sd_v
	sd_lo
	sd_hi))
(sd_put_raw sd_v sd_lo sd_hi sd_at sd_v sd_v sd_empty)
(assert-list-eq "onto a list of itself" (cat (doubles 7d) sd_none sd_at (doubles 7d) sd_none (doubles 7d) sd_none) sd_v)
(defq sd_many (doubles))
(times 5000 (sd_put_raw sd_many sd_lo sd_hi sd_at sd_flat sd_none sd_edge))
(assert-true "five thousand, each whole" (and (= (length sd_many) 40000) (every (# (eql %0 (cat sd_at sd_flat sd_none sd_edge))) (partition sd_many 8))))
(assert-error "a place of two numbers" (sd_put_raw sd_v sd_lo sd_hi (doubles 1d 1d) sd_empty sd_empty sd_empty) "wrong_types")
(assert-error "a box side of none" (sd_put_raw sd_v sd_empty sd_hi sd_at sd_empty sd_empty sd_empty) "wrong_types")
(assert-error "a list for a doubles" (sd_put_raw sd_v sd_lo sd_hi sd_at sd_empty sd_empty '()) "wrong_types")
(assert-error "one too few" (sd_put_raw sd_v sd_lo sd_hi sd_at sd_empty sd_empty) "wrong_types")
