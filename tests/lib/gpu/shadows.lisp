(report-header "GPU: the shade of the light, by maps of it")
;assures lib/gpu/shadow_kinds
;assures lib/gpu/shaders/shadows
;assures lib/gpu/shaders/shadow_slot
;assures lib/gpu/shaders/shadow_read
;assures lib/gpu/shaders/shadow_depth
;assures lib/gpu/shaders/shadow_cast

(import "gui/lisp.inc")
(import "lib/gpu/shadows.inc")
(import "lib/math/view.inc")
(import "lib/math/matrix.inc")
(import "lib/math/vector.inc")
(import "lib/consts/numbers.inc")

(defclass Shd-render () :nil
	;a render as far as which maps there are goes: by the GPU, one child
	(def this :jobs (list))
	(defmethod :gpu? () :t))

(defun shd-degrees (a) (* a (const (/ +double_pi 180d))))

(defun shd-sun (high round)
	;the way to a sun so high and so far round, degrees
	(defq h (shd-degrees high) a (shd-degrees round))
	(doubles (* (cos h) (cos a)) (sin h) (* (cos h) (sin a))))

(defun shd-look (at to)
	;an eye there, looking there: (eye forward sides view)
	(defq f (vec-norm (nums-sub to at)) r (vec-norm (vec-cross-3d f (doubles 0d 1d 0d))) u (vec-cross-3d r f))
	(list at f (view-sides f r u 0.6d 0.6d) (view-matrix (view-lens 0.6d 0.6d 0.1d 200d) (view-look r u f) at)))

(defun shd-frame (shadows render sun look owns)
	(bind '(eye forward sides &ignore) look)
	(each (lambda ((key mid halves must)) (. shadows :own key mid halves must)) owns)
	(. shadows :frame render sun eye forward sides))

(defun shd-nothing (&ignore) '())

(defun shd-passes (shadows)
	;the maps drawn, each its name and how many pixels across
	(map (# (slice %0 0 2)) (. shadows :passes (const shd-nothing))))

(defun shd-own-lens (shadows)
	;the view of the one object's own map, the sharpest read, and so first
	(second (first (. shadows :vals :box))))

(defun shd-on (lens place)
	;where a place is on a map, in its pixels from its edge, of 2048
	(defq p (mat4x4-vec4-mul lens (cat place (doubles 1d))))
	(list (* 1024d (+ 1d (first p))) (* 1024d (+ 1d (second p)))))

(defun shd-halves (turn)
	(defq c (cos turn) s (sin turn))
	(list (doubles (* 2.4d c) 0d (* 2.4d s)) (doubles 0d 0.8d 0d) (doubles (neg s) 0d c)))

(defq shd_stub (Shd-render) shd_up (doubles 0d 1d 0d) shd_sun (shd-sun 40d 75d)
	shd_side (shd-look (doubles 10d 5d 12d) shd_up)
	shd_one (Shadows (list (shadow-map "wide" 600d :every :due))))

;an object's own map: as it goes by, the view with it, and as the view comes to
;cut it, a mark on it is off where it was on the map by whole pixels alone,
;or its shade would crawl on it
(defun shd-mark (at look)
	(shd-frame shd_one shd_stub shd_sun look (list (list :box at (shd-halves 0.3d) :nil)))
	(shd-on (shd-own-lens shd_one) (nums-add at (doubles 0.7d 0.2d -0.3d))))
(defq shd_marks (map (lambda (i) (defq by (doubles (* 0.0371d i) 0d (* 0.0113d i)))
	(shd-mark (nums-add shd_up by) (shd-look (nums-add (doubles 10d 5d 12d) by) (nums-add shd_up by)))) '(0d 1d 2d 7d)))
(assert-list-eq "a mark on an object that moves is at the same place of its map" '() (filter (# (> (vec-dist
	(apply (const doubles) %0) (apply (const doubles) (first shd_marks))) 0.001d)) shd_marks))

;what of it is in sight is on its map, and of less of it a pixel is finer
(defq shd_near (doubles 0d 1.5d 5d) shd_cuts (map (lambda (x)
	(shd-frame shd_one shd_stub shd_sun (defq look (shd-look shd_near (doubles x 1d 0d))) (list (list :box shd_up (shd-halves 0d) :nil)))
	(defq lens (shd-own-lens shd_one) sight (shadow-sight shd_up (shd-halves 0d) shd_near (third look)))
	(list (first lens) (every (# (and (<= -1d (first %0) 1d) (<= -1d (second %0) 1d) (<= 0d (third %0) 1d)))
		(map (# (mat4x4-vec4-mul lens (cat %0 (doubles 1d)))) (if (list? sight) sight (list shd_up)))))) '(0d 3d 4d 6d)))
(assert-true "all in sight is on the map" (every (const second) shd_cuts))
(assert-true "and the less in sight, the finer it is" (apply (const <) (map (# (abs (first %0))) shd_cuts)))
(shd-frame shd_one shd_stub shd_sun (shd-look shd_near (doubles 14d 1d 0d)) (list (list :box shd_up (shd-halves 0d) :nil)))
(assert-list-eq "one out of sight has none" '() (shd-passes shd_one))

;as the eye goes on, a map of the world moves by whole pixels of it
(defq shd_wide (Shadows (list (shadow-map "wide" 64d))) shd_worlds (map (lambda (x)
	(shd-frame shd_wide shd_stub shd_sun (shd-look (doubles x 2d 0d) (doubles x 1d -5d)) '())
	(shd-on (second (first (. shd_wide :vals))) (doubles 1d 0d 2d))) '(0d 0.31d 3.007d)))
(assert-true "the world's pixels stay where they are in it" (every (lambda ((u v))
	(defq du (* 2d (- u (first (first shd_worlds)))) dv (* 2d (- v (second (first shd_worlds)))))
	(< (max (abs (- du (floor (+ du 0.5d)))) (abs (- dv (floor (+ dv 0.5d))))) 0.001d)) shd_worlds))

;a map laid on the floor: a place of the floor is at the same part of a
;pixel whatever way the light is, and one over it is where the light
;through it meets the floor, and nearer the light
(defq shd_ways (list (shd-sun 53d 0d) (shd-sun 53d 120d) (shd-sun 48d -80d)) shd_foot (doubles 11.7d 0d 2.9d)
	shd_floors (map (lambda (way)
			(defq lens (shadow-floor (doubles 7.3d 0d 4.1d) way 13d 60d (/ 13d 2048d)))
			(map (# (mat4x4-vec4-mul lens (cat %0 (doubles 1d)))) (list shd_foot (nums-add shd_foot (nums-scale way 2d)))))
		shd_ways))
(assert-list-eq "on a map of the floor what is still stays still as the light goes round, and its shade is at its foot" '() (filter (lambda ((at up))
		(or (> (vec-dist (slice at 0 2) (slice (first (first shd_floors)) 0 2)) 0.00001d) (> (vec-dist (slice at 0 2) (slice up 0 2)) 0.00001d)
			(>= (third up) (third at))))
	shd_floors))

;boxes at random, against the eight corners of each through the light's view:
;in it unless all of them are past the one side
(defq shd_wrong 0 shd_in 0 shd_lean (shadow-square (doubles 0d 0d 0d) (vec-norm (doubles 0.6d -0.8d 0d)) 100d 200d))
(defun shd-rand (most) (- (/ (n2d (random 200001)) (/ 100000d most)) most))
(times 500
	(defq lo (doubles (shd-rand 150d) (shd-rand 150d) (shd-rand 150d)) hi (nums-add lo (doubles (+ (shd-rand 9d) 10d) (+ (shd-rand 9d) 10d) (+ (shd-rand 9d) 10d)))
		ends (list lo hi) at (map (lambda ((x y z)) (mat4x4-vec4-mul shd_lean (doubles (first (elem-get ends x)) (second (elem-get ends y)) (third (elem-get ends z)) 1d)))
			'((0 0 0) (1 0 0) (0 1 0) (1 1 0) (0 0 1) (1 0 1) (0 1 1) (1 1 1)))
		by_hand (if (every (lambda (i least) (and (some (# (>= (elem-get %0 i) least)) at) (some (# (<= (elem-get %0 i) 1d)) at)))
			'(0 1 2) (list -1d -1d 0d)) :t) got (shadow-box? shd_lean lo hi))
	(if got (++ shd_in))
	(unless (eql got by_hand) (++ shd_wrong)))
(assert-list-eq "500 boxes at random are on a map or not as by their corners, some of them on it" '(0 :t) (list shd_wrong (< 0 shd_in 500)))
(assert-error "a view cut short" (shadow-box? (doubles 1d) (doubles 0d 0d 0d) (doubles 0d 0d 0d)) {(shadow-box? lens lo hi) wrong_types})

;when a map is drawn
(defq shd_due (Shadows (list (shadow-map "due" 600d :every :due :ahead 0.4d) (shadow-map "third" 60d :every 3) (shadow-map "each" 20d))))
(defun shd-drawn (sun look)
	(shd-frame shd_due shd_stub sun look '())
	(map (const first) (shd-passes shd_due)))
(defq shd_ahead (shd-look (doubles 0d 2d 0d) (doubles 0d 1d -9d)))
(assert-list-eq "all at the first, then one each frame, one each third, one when it is due"
	'(("due" "third" "each") ("each") ("third" "each") ("each") ("each") ("third" "each"))
	(map (lambda (&ignore) (shd-drawn shd_sun shd_ahead)) '(0 1 2 3 4 5)))
(assert-list-eq "due as the eye has gone on, as it looks round, as it is told, and as the light turns"
	'(("due" "each") ("due" "each") ("due" "third" "each") ("due" "each"))
	(list (shd-drawn shd_sun (shd-look (doubles 100d 2d 0d) (doubles 100d 1d -9d)))
		(shd-drawn shd_sun (shd-look (doubles 100d 2d 0d) (doubles 109d 1d 0d)))
		(progn (. shd_due :stale "due") (shd-drawn shd_sun (shd-look (doubles 100d 2d 0d) (doubles 109d 1d 0d))))
		(shd-drawn (shd-sun 43d 75d) (shd-look (doubles 100d 2d 0d) (doubles 109d 1d 0d)))))
(shd-drawn :nil shd_ahead)
(assert-list-eq "no light, no maps" '(:nil () 0d) (list (. shd_due :on?) (shd-passes shd_due) (first (second (first (. shd_due :vals))))))

;three objects, room for two, one of them that must have it: who has one as
;the rungs go down, each let go of by easing, and never more than there is
;room for
(defq shd_most (Shadows (list (shadow-map "wide" 600d :every :due)) 1 1024) shd_far (shd-look (doubles 0d 4d 16d) shd_up))
(defun shd-three (near) (map (lambda ((key x must)) (list key (doubles x 1d 0d) (shd-halves 0d) must))
	(if near '((:a 0d :nil) (:b 6d :nil) (:must -7d :t)) '((:a 6d :nil) (:b 0d :nil) (:must -7d :t)))))
(defun shd-most (near) (shd-frame shd_most shd_stub shd_sun shd_far (shd-three near)) (length (shd-passes shd_most)))
(defun shd-has (key) (nql (first (. shd_most :pictures key)) (first (. shd_most :pictures))))
(assert-list-eq "the nearer and the one that must" '(3 2) (list (shd-most :t) (shd-most :t)))
(assert-list-eq "the other has it once the first has eased out" '(2 2) (list
	(reduce (lambda (most_drawn &ignore) (max most_drawn (shd-most :nil))) (map! (const !) '() 0 40) 0)
	(length (. shd_most :passes (const shd-nothing)))))
(. shd_most :rung 9)
(times 20 (shd-most :nil))
(assert-list-eq "at the last rung the one that must, of half the pixels" '(("own" 512))
	(map (# (list (slice (first %0) 0 3) (second %0))) (shd-passes shd_most)))

;five objects, the two biggest drawn each frame and the rest by turns, each
;of those whole on its map, that goes along with it meanwhile
(defq shd_turns (Shadows (list (shadow-map "wide" 600d :every :due)) 5 1024 :nil :nil 2))
(defun shd-five (by)
	(shd-frame shd_turns shd_stub shd_sun shd_far (map (# (list %0 (nums-add (doubles (* 3d (n2d (- %0 2))) 1d (* -4d (n2d %0))) by) (shd-halves 0d) :nil)) '(0 1 2 3 4)))
	(sort (map (const last) (filter (# (num? (last %0))) (map (# (list (first %0) (last %0))) (get :due shd_turns)))) (const -)))
(assert-list-eq "all at the first, then the two and one more, each in its turn" '((0 1 2 3 4) (0 1 2) (0 1 3) (0 1 4) (0 1 2))
	(map (lambda (&ignore) (shd-five (doubles 0d 0d 0d))) '(0 1 2 3 4)))
(defun shd-four (by) (shd-on (second (first (. shd_turns :vals 4))) (nums-add (doubles 6.5d 1.2d -16.3d) by)))
(defq shd_was (shd-four (doubles 0d 0d 0d)) shd_by (doubles 0.4d 0.1d -0.3d))
(shd-five shd_by)
(assert-true "a map not drawn this frame goes with its object" (< (vec-dist (apply (const doubles) shd_was) (apply (const doubles) (shd-four shd_by))) 0.001d))

;what the maps say, and what a line to the light says, in a scene of what goes wrong:
;land that rolls, with a low sun along it, a slab, a wall thinner than the
;wide map's pixel, posts and a rail, a box on a box and a ball
(defq shd_size 256 shd_files '("tests/gpu/test_shadow_vertex.shader" "tests/gpu/test_shadow_judge.shader")
	shd_cast '("tests/gpu/test_shadow_cast.shader" "lib/gpu/shaders/shadow_depth.shader") shd_corners (list) shd_tris (floats))
(defun shd-tri (a b c &optional na nb nc)
	(defq n (vec-norm (vec-cross-3d (nums-sub b a) (nums-sub c a))))
	(each (# (push shd_corners %0 (ifn %1 n))) (list a b c) (list na nb nc))
	(push shd_tris (nums-convert (cat a b c) (floats))))
(defun shd-quad (a b c d) (shd-tri a b c) (shd-tri a c d))
(defun shd-box (at half turn)
	(defq cs (cos turn) sn (sin turn) m -1d o 1d p (lambda (x y z)
		(defq px (* x (first half)) pz (* z (third half)))
		(nums-add at (doubles (+ (* cs px) (* sn pz)) (* y (second half)) (- (* cs pz) (* sn px))))))
	(shd-quad (p m m o) (p o m o) (p o o o) (p m o o)) (shd-quad (p o m m) (p m m m) (p m o m) (p o o m))
	(shd-quad (p o m o) (p o m m) (p o o m) (p o o o)) (shd-quad (p m m m) (p m m o) (p m o o) (p m o m))
	(shd-quad (p m o o) (p o o o) (p o o m) (p m o m)) (shd-quad (p m m m) (p o m m) (p o m o) (p m m o)))
(defun shd-land (i j)
	(defq x (* 4d (n2d (- i 8))) z (* 4d (n2d (- j 8))))
	(doubles x (+ (* 0.6d (sin (* x 0.25d))) (* 0.5d (cos (* z 0.31d)))) z))
(defun shd-ball (at r n)
	(defq p (lambda (i j) (defq a (/ (* +double_pi (n2d i)) (n2d n)) b (/ (* +double_2pi (n2d j)) (n2d (* 2 n))))
		(doubles (* (sin a) (cos b)) (cos a) (* (sin a) (sin b)))) q (lambda (v) (nums-add at (nums-scale v r))))
	(times n (defq i (!)) (times (* 2 n)
		(defq a (p i (!)) b (p (inc i) (!)) c (p (inc i) (inc (!))) d (p i (inc (!))))
		(if (< i (dec n)) (shd-tri (q a) (q c) (q b) a c b))
		(if (> i 0) (shd-tri (q a) (q d) (q c) a d c)))))
(each! (lambda () (defq i (!)) (each! (lambda () (shd-quad (shd-land i (!)) (shd-land i (inc (!))) (shd-land (inc i) (inc (!))) (shd-land (inc i) (!)))) '() 0 16)) '() 0 16)
(each (lambda ((x y z hx hy hz turn)) (shd-box (doubles x y z) (doubles hx hy hz) turn))
	'((-6d 3d -4d 2d 4d 2d 0.4d) (5d 1d -6d 0.05d 3d 4d 0.3d) (3d 1d 5d 1d 1d 1d 0.7d) (3d 2.3d 5d 0.5d 0.3d 0.5d 0.1d) (-4d 4d 8d 5d 0.06d 0.06d 0d)
		(-8d 2d 8d 0.06d 2.5d 0.06d 0d) (-6d 2d 8d 0.06d 2.5d 0.06d 0d) (-4d 2d 8d 0.06d 2.5d 0.06d 0d) (-2d 2d 8d 0.06d 2.5d 0.06d 0d) (0d 2d 8d 0.06d 2.5d 0.06d 0d)))
(shd-ball (doubles 8d 3d 3d) 1.8d 10)

(defun shd-wait (done)
	(until (done) (mail-timeout (first shd_select) 20000 0) (. shd_render :read shd_select 0) (. shd_render :tick)))

(defun shd-judged ()
	;of the frame, of 100000 places the light could reach, how many the maps have
	;dark that are lit, and lit that are dark
	(defq stream (memory-stream) dark 0 lit 0 seen 0)
	(pixmap-write (getf shd_canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(defq pixels (read-blk stream (* 8 shd_size shd_size)))
	(each! (lambda () (defq c (code pixels 4 (* 4 (!))))
		(if (/= (logand c 0xff) 0) (++ seen)) (if (> (logand (>> c 16) 0xff) 64) (++ dark)) (if (> (logand (>> c 8) 0xff) 64) (++ lit))) '() 0 (* shd_size shd_size))
	(list (/ (* 100000 dark) (max 1 seen)) (/ (* 100000 lit) (max 1 seen))))

(defun shd-shot (maps soft high look owns slack)
	(defq shadows (Shadows maps 4 2048 soft) sun (shd-sun high 75d))
	(shd-frame shadows shd_render sun look owns)
	(defq draws (list (list 0 (list (list 'lens (last look))) (cat (list (list 'sun sun) (list 'slack slack) (list 'count (/ (length shd_tris) 9)))
			(. shadows :vals (if (nempty? owns) :box))) (cat (. shadows :pictures (if (nempty? owns) :box)) (list (list shd_buf 1))) shd_files))
		passes (. shadows :passes (lambda (vals near casts key) (list (list 0 vals '() '() shd_cast)))))
	(shd-wait (# (not (. shd_render :busy))))
	(def shd_render :how :nil)
	(shd-wait (lambda () (cond ((. shd_render :busy) :nil) ((find (get :how shd_render) '(:gpu :gpu_copy))) ((. shd_render :frame draws passes) :nil))))
	(shd-judged))

(if (/= (gpu-format) +gpu_code_none)
	(progn
		(defq shd_canvas (canvas-shared shd_size shd_size 1) shd_select (list (mail-mbox)) shd_buf (buf (* 4 (length shd_tris)))
			shd_render (Render-tris shd_canvas (first shd_files) (second shd_files))
			shd_over (shd-look (doubles 14d 9d 16d) (doubles 0d 1d 0d)) shd_low (shd-look (doubles -3d 3d 14d) (doubles 1d 2d 0d)))
		(buf-set shd_buf 0 (* 4 (length shd_tris)) shd_tris)
		(def shd_render :clear +argb_black :cull :t)
		(. shd_render :mesh 0 (reduce (# (push %0 (nums-convert %1 (floats)))) shd_corners (floats)) (first shd_files))
		(defq shd_got (list))
		(each (lambda ((name maps soft owns slack most_dark most_lit))
				(each (lambda ((high look))
						(bind '(dark lit) (shd-shot maps soft high look owns slack))
						(if (or (> dark most_dark) (> lit most_lit)) (push shd_got (list name high dark lit))))
					(list (list 12d shd_over) (list 12d shd_low) (list 50d shd_over) (list 50d shd_low))))
			(list (list "one" (list (shadow-map "near" 60d :texels 2048 :deep 120d :soft +shadow_soft_one)) +shadow_soft_one '() 0.07d 40 120)
				(list "three" (list (shadow-map "near" 60d :texels 2048 :deep 120d :soft +shadow_soft_three)) +shadow_soft_three '() 0.1d 40 120)
				(list "dither" (list (shadow-map "near" 60d :texels 2048 :deep 120d)) +shadow_soft_dither '() 0.1d 40 120)
				(list "deep" (list (shadow-map "near" 60d :texels 2048 :deep 8000d)) +shadow_soft_dither '() 0.1d 40 120)
				(list "own" (list (shadow-map "wide" 600d :every :due :deep 1500d))
					+shadow_soft_dither (list (list :box (doubles 3d 1.5d 5d) (list (doubles 8d 0d 0d) (doubles 0d 0d 8d) (doubles 0d 3d 0d)) :nil)) 0.4d 120 40)))
		(assert-list-eq "what is lit or dark is so by the maps" '() shd_got)
		(. shd_render :close)
		(setq shd_render :nil)
		(. shd_canvas :sub)
		(setq shd_canvas :nil))
	(test-skip "the shade drawn" "no GPU"))
