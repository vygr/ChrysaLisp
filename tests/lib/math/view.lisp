(report-header "View: an eye's look, lens, sides and what they see")

(import "lib/math/view.inc")

;an eye at a place looking along minus z, x to its right, y up; a frame
;1 wide either way and 1/2 high at a distance of 1
(defq tv_eye (doubles +double_1 +double_2 +double_3) tv_forward (doubles +double_0 +double_0 +double_-1)
	tv_right (doubles +double_1 +double_0 +double_0) tv_up (doubles +double_0 +double_1 +double_0)
	tv_near +double_1/2 tv_far (const (n2d 100))
	tv_sides (view-sides tv_forward tv_right tv_up +double_1 +double_1/2))
(defun tv-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tv-same? (a b) (every (const =) a b))

(assert-true "the frame's width of its shape" (= (view-spread +double_1/2 640 320) +double_1))
(assert-true "the look of an eye square to the world is no turn" (tv-same? (view-look tv_right tv_up tv_forward) (mat4x4-unity)))
(assert-true "the lens, the frustum with its edges at the near plane"
	(tv-same? (view-lens +double_1 +double_1/2 tv_near tv_far)
		(mat4x4-frustum +double_-1/2 +double_1/2 +double_1/4 +double_-1/4 tv_near tv_far)))
(defq tv_lens (view-lens +double_1 +double_1/2 tv_near tv_far) tv_look (view-look tv_right tv_up tv_forward))
(assert-true "the view of no eye, its turn alone" (tv-same? (view-matrix tv_lens tv_look) (mat4x4-mul tv_lens tv_look)))
(assert-true "the view, the world moved to the eye first"
	(tv-same? (view-matrix tv_lens tv_look tv_eye)
		(mat4x4-mul tv_lens (mat4x4-translate +double_-1 +double_-2 +double_-3))))
;a place ahead of the eye, at the frame's edge: x of w is 1
(defq tv_p (mat4x4-vec4-mul (view-matrix tv_lens tv_look tv_eye) (doubles +double_3 +double_2 +double_1 +double_1)))
(assert-true "a place at the frame's right edge" (= (first tv_p) (elem-get tv_p 3)))

;four sides, each the way in; what is seen is not out past any of them
(assert-eq "four sides" 4 (length tv_sides))
(assert-true "each of length 1" (every (# (< (abs (- (vec-dot %0 %0) +double_1)) (const (n2d 0.0001)))) tv_sides))
(assert-true "a ball ahead, seen" (view-ball? tv_sides tv_eye (tv-at 1 2 -7) +double_1))
(assert-true "one behind, not" (not (view-ball? tv_sides tv_eye (tv-at 1 2 13) +double_1)))
(assert-true "one out past the right side, not" (not (view-ball? tv_sides tv_eye (tv-at 41 2 -7) +double_1)))
(assert-true "but big enough, any of it" (view-ball? tv_sides tv_eye (tv-at 41 2 -7) (const (n2d 40))))
(assert-true "by its way from the eye" (view-way? tv_sides (tv-at 0 0 -10) +double_1))
(assert-true "a box ahead, seen" (view-box? tv_sides tv_eye (tv-at 0 1 -8) (tv-at 2 3 -6)))
(assert-true "a box above the frame, not" (not (view-box? tv_sides tv_eye (tv-at 0 30 -8) (tv-at 2 32 -6))))
(assert-true "a box across a side, seen" (view-box? tv_sides tv_eye (tv-at 5 1 -8) (tv-at 30 3 -6)))

;boxes at random, against the eight corners of each worked out by hand:
;seen unless all of them are out past the one side
(defun tv-rand (most) (- (/ (n2d (random 200001)) (/ (const (n2d 100000)) most)) most))
(defun tv-corners (lo hi)
	(map (lambda ((x y z)) (doubles (elem-get (list (first lo) (first hi)) x) (elem-get (list (second lo) (second hi)) y)
			(elem-get (list (third lo) (third hi)) z)))
		'((0 0 0) (1 0 0) (0 1 0) (1 1 0) (0 0 1) (1 0 1) (0 1 1) (1 1 1))))
(defq tv_wrong 0 tv_seen 0 tv_wide (const (n2d 60)))
(times 500
	(defq lo (doubles (tv-rand tv_wide) (tv-rand tv_wide) (tv-rand tv_wide))
		hi (nums-add lo (doubles (+ (tv-rand +double_8) +double_9) (+ (tv-rand +double_8) +double_9) (+ (tv-rand +double_8) +double_9)))
		at (map (# (nums-sub %0 tv_eye)) (tv-corners lo hi))
		by_hand (if (every (lambda (side) (some (# (>= (nums-dot side %0) +double_0)) at)) tv_sides) :t)
		got (view-box? tv_sides tv_eye lo hi))
	(if got (++ tv_seen))
	(unless (eql got by_hand) (++ tv_wrong)))
(assert-eq "500 boxes at random, as by their corners" 0 tv_wrong)
(assert-true "some seen and some not" (< 0 tv_seen 500))
(assert-true "no sides, all seen" (view-box? (list) tv_eye tv_eye tv_eye))
(assert-error "a place of two" (view-box? tv_sides (doubles +double_0 +double_0) tv_eye tv_eye) {(view-box? sides eye lo hi) wrong_types})
(assert-error "a side not a doubles" (view-box? (list 1) tv_eye tv_eye tv_eye) {(view-box? sides eye lo hi) wrong_types})

;the way through a place of the frame, and back by its own matrix
(assert-true "through its middle, ahead" (tv-same? (view-ray tv_right tv_up tv_forward +double_1 +double_1/2 +double_0 +double_0) tv_forward))
(defq tv_way (view-ray tv_right tv_up tv_forward +double_1 +double_1/2 +double_1/2 +double_-1)
	tv_seen_at (mat4x4-vec4-mul (view-matrix (view-lens +double_1 +double_1/2 tv_near tv_far) (view-look tv_right tv_up tv_forward) tv_eye)
		(cat (nums-add-scaled tv_eye tv_way +double_10) (doubles +double_1))))
(assert-true "what is along it is seen at that place" (< (+ (abs (- (/ (first tv_seen_at) (last tv_seen_at)) +double_1/2)) (abs (- (/ (second tv_seen_at) (last tv_seen_at)) +double_-1))) (const (n2d 0.0001))))

;one that runs steadily is in the middle of the view that follows it, and one
;that stands is come to
(defq tv_run (doubles +double_3 +double_0 +double_4) tv_dt (const (/ +double_1 (n2d 60))) tv_look (doubles +double_0 +double_0 +double_0) tv_pace (cat tv_look) tv_at (cat tv_look))
(times 240
	(setq tv_at (nums-add tv_at (nums-scale tv_run tv_dt)))
	(bind '(look pace) (view-follow tv_look tv_pace tv_at tv_run tv_dt +double_4))
	(setq tv_look look tv_pace pace))
(assert-true "it runs in the middle" (< (vec-dist tv_look tv_at) (const (n2d 0.02))))
(times 240
	(bind '(look pace) (view-follow tv_look tv_pace tv_at (doubles +double_0 +double_0 +double_0) tv_dt +double_4))
	(setq tv_look look tv_pace pace))
(assert-true "and is stopped at" (< (vec-dist tv_look tv_at) (const (n2d 0.02))))

;what an eye looks at to have all of a thing in the middle of its view: the near edge
;of its foot as far under that as the far edge of its top is over it
(defun tv-room (high reach over off)
	; (tv-room high reach over off) -> (over under)
	(defq look (view-middle high reach over off) s (sin over) c (cos over)
		seen (lambda (out up) (/ (- (* up c) (* out s)) (- off (* up s) (* out c)))))
	(list (seen (neg reach) (- high look)) (neg (seen reach (neg look)))))
(each (lambda ((high reach over off))
		(bind '(up down) (tv-room (n2d high) (n2d reach) (n2d over) (n2d off)))
		(assert-true (cat "as much room over it as under it, " (str high) " " (str reach) " " (str over) " " (str off)) (< (abs (- up down)) (* +double_1/20 (+ up down)))))
	'((1.2 0.6 0.62 6) (1.2 0.6 0.12 6) (0.7 0.6 0.9 5) (1.6 0.5 0.3 5) (1.0 0.6 0.62 30)))
(assert-true "never under its feet, nor over its head" (every (lambda ((high reach over off))
		(<= +double_0 (view-middle (n2d high) (n2d reach) (n2d over) (n2d off)) (n2d high)))
	'((0.5 2 0.1 1) (4 0.2 1.5 1) (1 1 1.5 2))))
