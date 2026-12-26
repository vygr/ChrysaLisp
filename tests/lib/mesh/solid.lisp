(import "lib/mesh/solid.inc")
(import "lib/mesh/check.inc")

;solids of the library: a hull of rings, its bevels told from its flats, and
;what is turned on a lathe
(defq sd_stride 8 sd_flat (doubles +double_1) sd_edge (doubles +double_2) sd_near (const (n2d 0.0001))
	sd_put (lambda (x h along) (doubles (n2d x) (n2d h) (n2d along))) sd_at (doubles +double_1 +double_2 +double_3))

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
			(and (> (vec-dot round n) +double_0) (> (vec-dot (nums-sub a mid) n) +double_0) (< (abs (- (vec-length n) +double_1)) sd_near)))
		'() :t 0 (/ (length v) (* 3 sd_stride))))

(defun sd-count (s what)
	(defq n 0)
	(each (# (if (= (last %0) what) (++ n))) (partition (solid-verts s) sd_stride))
	n)

(defq sd_rings '((-1.0 0.4 0.3 -0.2 0.2 0.1) (-0.8 0.5 0.4 -0.3 0.3 0.1) (0.8 0.5 0.4 -0.3 0.3 0.1) (1.0 0.4 0.3 -0.2 0.2 0.1))
	sd_plain (solid-make) sd_two (solid-make) sd_back (solid-make) sd_none (doubles +double_0 +double_0 +double_0))
(solid-hull sd_plain sd_put sd_rings sd_flat)
(solid-hull sd_two sd_put sd_rings sd_flat sd_edge)
(solid-hull sd_back sd_put (reverse sd_rings) sd_flat sd_edge)
(assert-true "a hull is closed" (sd-closed? sd_plain))
(assert-true "and faces out" (sd-out? sd_plain sd_none))
(assert-true "either way its rings are given" (and (sd-closed? sd_back) (sd-out? sd_back sd_none)))
(assert-eq "with no edge all of it is the one" 0 (sd-count sd_plain +double_2))
;its first length and its last, eight faces each, and four of the middle's
(assert-eq "its bevels are told from its flats" (* 20 6) (sd-count sd_two +double_2))
(assert-eq "and as many the other way" (* 20 6) (sd-count sd_back +double_2))
(assert-true "a corner of a bevel of the middle length is a cut one"
	(every (# (or (= (last %0) +double_1) (> (abs (third %0)) (const (n2d 0.79))) (< (abs (first %0)) (const (n2d 0.51))))) (partition (solid-verts sd_two) sd_stride)))

;turned: a drum on each axis, sharp, and a dome, soft
(defq sd_drum (list (list +double_0 +double_-1) (list +double_1 +double_-1) (list +double_1 +double_1 sd_edge) (list +double_1/2 +double_2) (list +double_0 +double_2)))
(each (lambda (axis)
	(defq s (solid-make))
	(solid-turned s 12 axis sd_at sd_drum sd_flat)
	(assert-true (cat "a drum on axis " (str axis) " is closed") (sd-closed? s))
	(assert-true "and faces out" (sd-out? s sd_at))
	(bind '(lo hi) (solid-box s))
	(assert-true "as long as its profile, along its axis" (and (= (elem-get lo axis) (- (elem-get sd_at axis) +double_1)) (= (elem-get hi axis) (+ (elem-get sd_at axis) +double_2))))
	(assert-eq "a length of its own is drawn as it says" (* 12 6) (sd-count s +double_2))) '(0 1 2))
(defq sd_ball (solid-make))
(solid-turned sd_ball 24 1 sd_none (map! (lambda ()
	(defq a (* (n2d (!)) (const (/ +double_pi (n2d 12)))))
	(list (if (find (!) '(0 12)) +double_0 (sin a)) (neg (cos a)))) '() 0 13) sd_flat :t)
(assert-true "a ball is closed" (sd-closed? sd_ball))
(assert-true "soft, its normals are near those of a ball"
	(every (# (> (vec-dot (slice %0 0 3) (slice %0 4 7)) (const (n2d 0.98)))) (partition (solid-verts sd_ball) sd_stride)))
