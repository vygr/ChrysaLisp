(report-header "GPU: the sun's map, a shade from the sun, lib/gpu/sun.inc")

(import "gui/lisp.inc")
(import "lib/gpu/sun.inc")

(defun sm-pixels (canvas size)
	(defq stream (memory-stream))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* size size 4)))

(defun sm-green (pixels x y size)
	(logand (>> (get-uint pixels (* 4 (+ (* y size) x))) 8) 0xff))

(defun sm-rect (x0 x1 y0 y1)
	;two triangles from x0 to x1 across and y0 to y1 up
	(floats (n2f x0) (n2f y0) (n2f x1) (n2f y0) (n2f x1) (n2f y1)
		(n2f x0) (n2f y0) (n2f x1) (n2f y1) (n2f x0) (n2f y1)))

;the map: the ground all over it, 0.6 from the sun, and a thing over a
;quarter of it, 0.3, nearer; the frame: the ground, lit by the map, the
;lens the view of no change, so the quarter the thing is over is in its
;shade, and no other. A thing over the top left, then over the bottom
;right, the map drawn again: its shade goes with it
(defq sm_size 64 sm_sun '("tests/gpu/test_sun_vertex.shader" "lib/gpu/shaders/sun_depth.shader")
	sm_lit '("tests/gpu/test_sun_ground.shader" "tests/gpu/test_sun_lit.shader")
	sm_unity (doubles +double_1 +double_0 +double_0 +double_0 +double_0 +double_1 +double_0 +double_0
		+double_0 +double_0 +double_1 +double_0 +double_0 +double_0 +double_0 +double_1))

(defun sm-map-draws (thing)
	(list (list 0 '((depth 0.6)) '() '() sm_sun) (list thing '((depth 0.3)) '() '() sm_sun)))

(defun sm-frame-draws (sun)
	(list (list 0 '((depth 0.6)) (list (list 'texels (n2d sm_size)))
		(list (. sun :picture)) sm_lit)))

(defun sm-sun (cpu)
	(defq sun (Sun-map sm_size (first sm_sun)) render (. sun :render))
	(. render :mesh 0 (sm-rect -1.0 1.0 -1.0 1.0))
	(. render :mesh 1 (sm-rect -1.0 0.0 0.0 1.0))
	(. render :mesh 2 (sm-rect 0.0 1.0 -1.0 0.0))
	(when cpu (def render :no_farm :t) (. render :mode :cpu))
	sun)

(defun sm-frame (canvas cpu)
	(defq render (Render-tris canvas (first sm_lit) (second sm_lit)))
	(def render :clear +argb_black)
	(. render :mesh 0 (sm-rect -1.0 1.0 -1.0 1.0) (first sm_lit))
	(when cpu (def render :no_farm :t) (. render :mode :cpu))
	render)

(defun sm-pump (render done)
	;the render's mail read till done says, or two minutes
	(defq select (list (mail-mbox)) t0 (pii-time))
	(until (or (done) (> (- (pii-time) t0) (const (* 120 +second))))
		(mail-timeout (first select) 20000 0)
		(bind '(idx msg) (. render :read select 0))
		(. render :tick))
	(done))

(defun sm-map (sun thing)
	;the map drawn with the thing, :t once it is whole
	(. sun :draw sm_unity (sm-map-draws thing))
	(sm-pump (. sun :render) (lambda () (or (not (. sun :busy)) (. sun :poll)))))

(defun sm-shot (sun canvas frame gpu)
	;a frame of the ground, by the GPU till it has drawn one, read back:
	;one given after the map was drawn, any still out let finish first
	(cond
		(gpu (sm-pump frame (lambda () (not (. frame :busy))))
			(def frame :how :nil)
			(sm-pump frame (lambda ()
				(cond
					((. frame :busy) :nil)
					((find (get :how frame) '(:gpu :gpu_copy)))
					((. frame :frame (sm-frame-draws sun)) :nil)))))
		((. frame :frame (sm-frame-draws sun))))
	(sm-pixels canvas sm_size))

(defun sm-check (pixels how dark)
	;the quarter dark in shade, the others lit
	(defq tl (sm-green pixels 12 12 sm_size) tr (sm-green pixels 52 12 sm_size)
		bl (sm-green pixels 12 52 sm_size) br (sm-green pixels 52 52 sm_size))
	(assert-true (cat how ": the quarter under the thing is in its shade, " dark)
		(< (if (eql dark :tl) tl br) 30))
	(assert-true (cat how ": the rest is in the sun")
		(and (> tr 225) (> bl 225) (> (if (eql dark :tl) br tl) 225))))

(defun sm-run (cpu how)
	(defq canvas (canvas-shared sm_size sm_size 1) sun (sm-sun cpu) frame (sm-frame canvas cpu))
	(assert-true (cat how ": a map is drawn") (sm-map sun 1))
	(sm-check (sm-shot sun canvas frame (not cpu)) how :tl)
	(assert-true (cat how ": the map is drawn again") (sm-map sun 2))
	(sm-check (sm-shot sun canvas frame (not cpu)) how :br)
	(. frame :close)
	(. sun :close))

;the map a pass of the frame that reads it, drawn by the GPU into a
;target its child keeps, nothing read back, (shader-strip): the frame
;names it as a picture "p sun"
(defun sm-pass-shot (canvas frame thing)
	(defq draws (list (list 0 '((depth 0.6)) (list (list 'texels (n2d sm_size))) (list "p sun") sm_lit))
		passes (list (list "sun" sm_size sm_size :nil (sm-map-draws thing))))
	(sm-pump frame (lambda () (not (. frame :busy))))
	(def frame :how :nil)
	(sm-pump frame (lambda ()
		(cond
			((. frame :busy) :nil)
			((find (get :how frame) '(:gpu :gpu_copy)))
			((. frame :frame draws passes) :nil))))
	(sm-pixels canvas sm_size))

(defun sm-run-pass (how)
	(defq canvas (canvas-shared sm_size sm_size 1) frame (sm-frame canvas :nil))
	(. frame :mesh 1 (sm-rect -1.0 0.0 0.0 1.0) (first sm_sun))
	(. frame :mesh 2 (sm-rect 0.0 1.0 -1.0 0.0) (first sm_sun))
	(sm-check (sm-pass-shot canvas frame 1) how :tl)
	(sm-check (sm-pass-shot canvas frame 2) how :br)
	(. frame :close))

;a box in a sun's view or not, (sun-box?): of a square 100 across round
;the middle, from 100 nearer the sun to 100 further, the light straight
;down and leaning; a box over its edge is in it, one past it or past its
;depth not
(defq sm_down (sun-lens (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_-1 +double_0) (const (n2d 100)) (const (n2d 200)) :nil)
	sm_lean (sun-lens (doubles +double_0 +double_0 +double_0) (vec-norm (doubles (const (n2d 0.6)) (const (n2d -0.8)) +double_0)) (const (n2d 100)) (const (n2d 200)) :nil))
(defun sm-box (x0 y0 z0 x1 y1 z1)
	(list (doubles (n2d x0) (n2d y0) (n2d z0)) (doubles (n2d x1) (n2d y1) (n2d z1))))
(each (lambda ((what lens box in))
		(assert-eq (cat "sun-box? " what) in (apply (const sun-box?) (cat (list lens) box))))
	(list (list "in the middle" sm_down (sm-box -1 -1 -1 1 1 1) :t)
		(list "over the edge" sm_down (sm-box 45 -1 -1 55 1 1) :t)
		(list "past the edge across" sm_down (sm-box 60 -1 -1 70 1 1) :nil)
		(list "past the edge up the map" sm_down (sm-box -1 -1 60 1 1 70) :nil)
		(list "over its far depth" sm_down (sm-box -1 -105 -1 1 -95 1) :t)
		(list "past its far depth" sm_down (sm-box -1 -150 -1 1 -140 1) :nil)
		(list "past its near depth" sm_down (sm-box -1 140 -1 1 150 1) :nil)
		(list "leaning, under the middle" sm_lean (sm-box -1 -1 -1 1 1 1) :t)
		(list "leaning, its shadow's way in" sm_lean (sm-box 30 -40 -1 32 -38 1) :t)
		(list "leaning, across past the edge" sm_lean (sm-box -1 -1 60 1 1 70) :nil)))

;a map laid on the floor: a place of the floor is at the same part of a
;pixel whatever way the light is, a place up from it is where the light
;through it meets the floor, and as deep as (sun-lens) has it
(defq sm_middle (doubles (const (n2d 7.3)) +double_0 (const (n2d 4.1))) +sm_size (n2d 13) +sm_deep (n2d 60) +sm_least (/ +double_1 (n2d 100000))
	sm_ways (map (# (vec-norm (apply (const doubles) (map (const n2d) %0)))) '((0.6 0.8 0.0) (-0.3 0.8 0.5) (0.1 0.7 -0.6)))
	sm_floor (lambda (way) (sun-lens-floor sm_middle way +sm_size +sm_deep 2048))
	sm_at (lambda (lens p) (mat4x4-vec4-mul lens (cat p (doubles +double_1))))
	sm_place (doubles (const (n2d 11.7)) +double_0 (const (n2d 2.9)))
	sm_near? (# (< (abs (- %0 %1)) +sm_least)))
(assert-true "a floor's place is the same on its map in any light" (progn
	(defq at (sm_at (sm_floor (first sm_ways)) sm_place))
	(every (# (defq by (sm_at (sm_floor %0) sm_place)) (and (sm_near? (first at) (first by)) (sm_near? (second at) (second by)))) sm_ways)))
(assert-true "a place in the light's way to another is over it on the map, and nearer the light" (every (lambda (way)
		(defq lens (sm_floor way) at (sm_at lens sm_place) by (sm_at lens (nums-add sm_place (nums-scale way +double_2))))
		(and (sm_near? (first at) (first by)) (sm_near? (second at) (second by)) (< (third by) (third at))))
	sm_ways))
(assert-true "it is as deep as across the light" (every (lambda (way)
		(defq by (sm_at (sun-lens sm_middle way +sm_size +sm_deep 2048) sm_place))
		(sm_near? (third by) (third (sm_at (sm_floor way) sm_place))))
	sm_ways))

;boxes at random, against the eight corners of each through the lens: in
;it unless all of them are past the one side
(defun sm-rand (most) (- (/ (n2d (random 200001)) (/ (const (n2d 100000)) most)) most))
(defq sm_wrong 0 sm_in 0 sm_wide (const (n2d 150)))
(times 500
	(defq lo (doubles (sm-rand sm_wide) (sm-rand sm_wide) (sm-rand sm_wide))
		hi (nums-add lo (doubles (+ (sm-rand +double_9) +double_10) (+ (sm-rand +double_9) +double_10) (+ (sm-rand +double_9) +double_10)))
		ends (list lo hi) at (map (lambda ((x y z)) (mat4x4-vec4-mul sm_lean (doubles (first (elem-get ends x)) (second (elem-get ends y)) (third (elem-get ends z)) +double_1)))
			'((0 0 0) (1 0 0) (0 1 0) (1 1 0) (0 0 1) (1 0 1) (0 1 1) (1 1 1)))
		by_hand (if (every (lambda (i least) (and (some (# (>= (elem-get %0 i) least)) at) (some (# (<= (elem-get %0 i) +double_1)) at)))
			'(0 1 2) (list +double_-1 +double_-1 +double_0)) :t)
		got (sun-box? sm_lean lo hi))
	(if got (++ sm_in))
	(unless (eql got by_hand) (++ sm_wrong)))
(assert-eq "500 boxes at random, as by their corners" 0 sm_wrong)
(assert-true "some in it and some not" (< 0 sm_in 500))
(assert-error "a lens cut short" (sun-box? (doubles +double_1) (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0)) {(sun-box? lens lo hi) wrong_types})

(cond
	((not (canvas-shared 4 4 1)) (test-skip "the sun's map" "this host has no shared memory"))
	((= (gpu-format) +gpu_code_none)
		(sm-run :t "the CPU")
		(test-skip "the GPU's sun map" "this host has no GPU"))
	(:t (sm-run :t "the CPU")
		(sm-run :nil "the GPU")
		(sm-run-pass "the GPU, the map a pass")))

;a map as the inputs of a shader, by the name it has there
(assert-list-eq "a map's pixels across, and how a face leans in one" (list 'near_texels +double_4 'near_bias +double_1/4) (apply (const cat) (sun-vals "near" 4 +double_2 +double_2)))
(assert-list-eq "in so many of them" (list 'sun_texels +double_4 'sun_bias +double_1/2) (apply (const cat) (sun-vals "sun" 4 +double_2 +double_2 +double_2)))
(assert-list-eq "how far out from a face it is looked up" (list 'sun_push +double_1) (sun-push "sun" 4 +double_2 +double_2))
