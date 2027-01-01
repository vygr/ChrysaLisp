(report-header "View: an eye's look, lens, sides and what they see")

(import "lib/math/view.inc")

;an eye at a place looking along minus z, x to its right, y up; a frame
;1 wide either way and 1/2 high at a distance of 1
(defq tv_eye (doubles 1d 2d 3d) tv_forward (doubles 0d 0d -1d)
	tv_right (doubles 1d 0d 0d) tv_up (doubles 0d 1d 0d)
	tv_near 0.5d tv_far 100d
	tv_sides (view-sides tv_forward tv_right tv_up 1d 0.5d))
(defun tv-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tv-same? (a b) (every (const =) a b))

(assert-list-eq "the frame's width of its shape, the look of an eye square to the world is no turn" '(:t :t) (list
	(= (view-spread 0.5d 640 320) 1d)
	(if (tv-same? (view-look tv_right tv_up tv_forward) (mat4x4-unity)) :t)))
(assert-true "the lens, the frustum with its edges at the near plane"
	(tv-same? (view-lens 1d 0.5d tv_near tv_far)
		(mat4x4-frustum -0.5d 0.5d 0.25d -0.25d tv_near tv_far)))
(defq tv_lens (view-lens 1d 0.5d tv_near tv_far) tv_look (view-look tv_right tv_up tv_forward))
(assert-true "the view of no eye, its turn alone" (tv-same? (view-matrix tv_lens tv_look) (mat4x4-mul tv_lens tv_look)))
(assert-true "the view, the world moved to the eye first"
	(tv-same? (view-matrix tv_lens tv_look tv_eye)
		(mat4x4-mul tv_lens (mat4x4-translate -1d -2d -3d))))
;a place ahead of the eye, at the frame's edge: x of w is 1
(defq tv_p (mat4x4-vec4-mul (view-matrix tv_lens tv_look tv_eye) (doubles 3d 2d 1d 1d)))
(assert-true "a place at the frame's right edge" (= (first tv_p) (elem-get tv_p 3)))

;four sides, each the way in; what is seen is not out past any of them
(assert-list-eq "one behind, not, one out past the right side, not, but big enough, any of it, by its way from the eye" '(:t :t :t :t) (list
	(not (view-ball? tv_sides tv_eye (tv-at 1 2 13) 1d))
	(not (view-ball? tv_sides tv_eye (tv-at 41 2 -7) 1d))
	(if (view-ball? tv_sides tv_eye (tv-at 41 2 -7) 40d) :t)
	(if (view-way? tv_sides (tv-at 0 0 -10) 1d) :t)))

;boxes at random, against the eight corners of each worked out by hand:
;seen unless all of them are out past the one side
(defun tv-rand (most) (- (/ (n2d (random 200001)) (/ 100000d most)) most))
(defun tv-corners (lo hi)
	(map (lambda ((x y z)) (doubles (elem-get (list (first lo) (first hi)) x) (elem-get (list (second lo) (second hi)) y)
			(elem-get (list (third lo) (third hi)) z)))
		'((0 0 0) (1 0 0) (0 1 0) (1 1 0) (0 0 1) (1 0 1) (0 1 1) (1 1 1))))
(defq tv_wrong 0 tv_seen 0 tv_wide 60d)
(times 500
	(defq lo (doubles (tv-rand tv_wide) (tv-rand tv_wide) (tv-rand tv_wide))
		hi (nums-add lo (doubles (+ (tv-rand 8d) 9d) (+ (tv-rand 8d) 9d) (+ (tv-rand 8d) 9d)))
		at (map (# (nums-sub %0 tv_eye)) (tv-corners lo hi))
		by_hand (if (every (lambda (side) (some (# (>= (nums-dot side %0) 0d)) at)) tv_sides) :t)
		got (view-box? tv_sides tv_eye lo hi))
	(if got (++ tv_seen))
	(unless (eql got by_hand) (++ tv_wrong)))
(assert-eq "500 boxes at random, as by their corners" 0 tv_wrong)
(assert-true "some seen and some not" (< 0 tv_seen 500))
(assert-true "no sides, all seen" (view-box? (list) tv_eye tv_eye tv_eye))
(assert-error "a place of two" (view-box? tv_sides (doubles 0d 0d) tv_eye tv_eye) {(view-box? sides eye lo hi) wrong_types})
(assert-error "a side not a doubles" (view-box? (list 1) tv_eye tv_eye tv_eye) {(view-box? sides eye lo hi) wrong_types})

;the way through a place of the frame, and back by its own matrix
(assert-true "through its middle, ahead" (tv-same? (view-ray tv_right tv_up tv_forward 1d 0.5d 0d 0d) tv_forward))
(defq tv_way (view-ray tv_right tv_up tv_forward 1d 0.5d 0.5d -1d)
	tv_seen_at (mat4x4-vec4-mul (view-matrix (view-lens 1d 0.5d tv_near tv_far) (view-look tv_right tv_up tv_forward) tv_eye)
		(cat (nums-add-scaled tv_eye tv_way 10d) (doubles 1d))))
(assert-true "what is along it is seen at that place" (< (+ (abs (- (/ (first tv_seen_at) (last tv_seen_at)) 0.5d)) (abs (- (/ (second tv_seen_at) (last tv_seen_at)) -1d))) 0.0001d))

;one that runs steadily is in the middle of the view that follows it, and one
;that stands is come to
(defq tv_run (doubles 3d 0d 4d) tv_dt (const (/ 1d 60d)) tv_look (doubles 0d 0d 0d) tv_pace (cat tv_look) tv_at (cat tv_look))
(times 240
	(setq tv_at (nums-add tv_at (nums-scale tv_run tv_dt)))
	(bind '(look pace) (view-follow tv_look tv_pace tv_at tv_run tv_dt 4d))
	(setq tv_look look tv_pace pace))
(assert-true "it runs in the middle" (< (vec-dist tv_look tv_at) 0.02d))
(times 240
	(bind '(look pace) (view-follow tv_look tv_pace tv_at (doubles 0d 0d 0d) tv_dt 4d))
	(setq tv_look look tv_pace pace))
(assert-true "and is stopped at" (< (vec-dist tv_look tv_at) 0.02d))

;what an eye looks at to have all of a thing in the middle of its view: the near edge
;of its foot as far under that as the far edge of its top is over it
(defun tv-room (high reach over off)
	; (tv-room high reach over off) -> (over under)
	(defq look (view-middle high reach over off) s (sin over) c (cos over)
		seen (lambda (out up) (/ (- (* up c) (* out s)) (- off (* up s) (* out c)))))
	(list (seen (neg reach) (- high look)) (neg (seen reach (neg look)))))
(assert-list-eq "as much room over it as under it, from low down, high up, near and far" '() (filter (lambda ((high reach over off))
		(bind '(up down) (tv-room (n2d high) (n2d reach) (n2d over) (n2d off)))
		(not (< (abs (- up down)) (* 0.05d (+ up down)))))
	'((1.2 0.6 0.62 6) (1.2 0.6 0.12 6) (0.7 0.6 0.9 5) (1.6 0.5 0.3 5) (1.0 0.6 0.62 30))))
(assert-true "never under its feet, nor over its head" (every (lambda ((high reach over off))
		(<= 0d (view-middle (n2d high) (n2d reach) (n2d over) (n2d off)) (n2d high)))
	'((0.5 2 0.1 1) (4 0.2 1.5 1) (1 1 1.5 2))))

;what the pointer is on, of three things of size 1: none behind the eye, nor one its line goes by at more
;than that, unless it is so far off that there is slack
(defq tv_things (list (tv-at 0 0 10) (tv-at 1 0 -10) (doubles 0.5d 0d -10d)) tv_none (tv-at 0 0 0))
(assert-list-eq "the nearest its line, none by too much, and one far off by the slack" '(2 :nil 1)
	(list (view-nearest tv_things tv_none tv_forward 1d 0d)
		(view-nearest (slice tv_things 0 2) tv_none tv_forward 1d 0d)
		(view-nearest (slice tv_things 0 2) tv_none tv_forward 1d 0.2d)))
