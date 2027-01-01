(report-header "GPU: a shower of sparks thrown off a hit")

(import "lib/gpu/sparks.inc")

;a piece is where from, its velocity, its axis, its spin, its size and when
(defun sk-thrown (shards streaks &rest more)
	; (sk-thrown shards streaks [scale away small]) -> ((piece ...) (piece ...))
	;the shards and the streaks of a throw
	(defq sparks (Particles (list 7 8) +sparks_life))
	(apply (const sparks-throw) (cat (list sparks (doubles 1d 2d 3d) 4d shards streaks) more))
	(defq draws (. sparks :draws 4d '() '() '() '()))
	(map (lambda (mesh) (defq draw (some (# (if (= (first (first %0)) mesh) %0)) draws))
		(if draw (partition (nums-convert (second (first draw)) (doubles)) +particle_floats) '())) '(7 8)))
(defun sk-speed (piece)
	(vec-length (slice piece 3 6)))
(defq +sk_eps 0.0001d)

(bind '(sk_shards sk_streaks) (sk-thrown 30 40))
(assert-list-eq "so many of each, each of its own mesh" '(30 40) (list (length sk_shards) (length sk_streaks)))
(assert-list-eq "all from the one place, now, each about an axis a unit long, every way" '(:t :t :t) (list
	(if (every (# (and (eql (slice %0 0 3) (const (doubles 1d 2d 3d))) (= (last %0) 4d))) (cat sk_shards sk_streaks)) :t)
	(if (every (# (< (abs (- (vec-length (slice %0 6 9)) 1d)) +sk_eps)) sk_shards) :t)
	(if (every (lambda (at) (and (some (# (> (elem-get %0 at) 0d)) sk_streaks) (some (# (< (elem-get %0 at) 0d)) sk_streaks))) '(3 4 5)) :t)))
(assert-true "each its own speed and a shard its own size, a streak all the one width" (and
	(/= (sk-speed (first sk_shards)) (sk-speed (second sk_shards))) (/= (elem-get (first sk_shards) 10) (elem-get (second sk_shards) 10))
	(every (# (= (elem-get %0 10) (elem-get (first sk_streaks) 10))) sk_streaks)))
(assert-list-eq "a throw of none, and of one kind" '((0 0) (3 0) (0 2)) (map (lambda ((a b)) (map (const length) (sk-thrown a b))) '((0 0) (3 0) (0 2))))

(defq sk_away (doubles 0d -1d 0d))
(assert-true "off a face none goes into it" (every (# (every (# (>= (nums-dot (slice %0 3 6) sk_away) 0d)) %0)) (sk-thrown 30 30 1d sk_away)))
(assert-true "at no scale none goes anywhere, and a shard has no size" (every (# (and (= (sk-speed %0) 0d) (= (elem-get %0 10) 0d)))
	(first (sk-thrown 5 0 0d))))
(assert-true "small is a streak so many times as wide" (< (abs (- (elem-get (first (second (sk-thrown 0 1 1d :nil 3d))) 10)
	(* 3d (elem-get (first sk_streaks) 10)))) +sk_eps))
