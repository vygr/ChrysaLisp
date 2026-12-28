;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sheet of a station's plates, a pixel shader for an app's bake,
; Trench's apps/demos/trench/bake_panels.lisp and Fleet's
; apps/demos/fleet/bake_hull.lisp, with lib/gpu/shaders/sky_vertex.shader
; over all of the picture: sixteen designs of a plate, four by four, each a plate's
; whole face. A design is of its number: its bevelled edge, split into
; smaller plates or not, a recess or a boss, vents, bolts, a pipe, a
; hatch, and its scratches. which, a +sheet, the bump, the slope of the face
; across and down in the red and green, 1/2 flat, and how open it is in
; the blue, darker in a groove or a recess; or the paint, a tint
; about 1/2, worn bright on edges and scratches and dark with grime in
; the hollows, a design now and then with a band of warning stripes.
; Tarnish is not here, it would repeat: Trench's trench_lit.shader lays
; it over the station by noise of where a place is, as Drive's trees are
; tinted. How worn it is, wear, 1 as Trench's, 0 pristine, no scratches
; and no edges worn bright, as Fleet's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/sdf.shader")
(import "lib/gpu/shaders/kind.shader")
(import "lib/gpu/kinds.inc")

;0 the bump, 1 the paint; how many pixels across a design; how worn
(definput :float which design_pixels)
(definput :float wear 1.0)

(defvarying :vec2 screen)

;designs across, the bevel at a plate's edge, the slope that is the
;full red or green, a pixel of a design
(defconst tiles 4.0 bevel 0.035 slope_most 24.0)

;a number of design d and a key k, 0 to 1
(defun pick :float (:float d k)
	(hash (+ (* d 17.31) (* k 3.71) 1.0)))

;how far p is outside the rectangle of middle c and half size h, less
;than 0 inside
(defun rect :float (:vec2 p c h)
	(defq d (- (abs (- p c)) h))
	(+ (min (max (:x d) (:y d)) 0.0) (length (max d 0.0))))

;1 inside a shape of distance dist, 0 outside, the step soft over w
(defun inside :float (:float dist w)
	(clamp (/ (- w dist) (* 2.0 w)) 0.0 1.0))

;a dome of radius r at a distance dist from its middle, 1 high
(defun dome :float (:float dist r)
	(defq t (clamp (/ dist r) 0.0 1.0))
	(sqrt (- 1.0 (* t t))))

;a scratch of design d, of key k: 1 on it, 0 off it, a short straight
;line at random, a pixel or so wide
(defun scratch :float (:vec2 p :float d k)
	(defq a (vec2 (pick d k) (pick d (+ k 1.0))) turn (* 6.2832 (pick d (+ k 2.0)))
		b (+ a (* (vec2 (cos turn) (sin turn)) (+ 0.04 (* 0.3 (pick d (+ k 3.0)))))))
	(- 1.0 (ease 0.0 0.005 (segment (vec3 p 0.0) (vec3 a 0.0) (vec3 b 0.0)))))

;the scratches of design d, how much of one there is at p
(defun scratches :float (:vec2 p :float d)
	(min 1.0 (+ (scratch p d 30.0) (scratch p d 34.0) (scratch p d 38.0) (scratch p d 42.0)
		(scratch p d 46.0) (scratch p d 50.0) (scratch p d 54.0))))

;the height of design d at p, 0 to 1 across the plate, 0 its face
(defun height :float (:vec2 p :float d)
	(defq e (min (min (:x p) (- 1.0 (:x p))) (min (:y p) (- 1.0 (:y p))))
		;the plate's edge bevelled down to the seam
		h (* -0.6 (- 1.0 (ease 0.0 bevel e)))
		;split into two plates, across or down, by a groove
		split (+ 0.3 (* 0.4 (pick d 2.0))) along (:y p))
	(if (< (pick d 3.0) 0.5) (setq along (:x p)))
	(if (< (pick d 1.0) 0.55)
		(setq h (- h (* 0.45 (- 1.0 (ease 0.0 0.014 (abs (- along split))))))))
	;a recess, or a boss, and in a recess now and then vents
	(when (< (pick d 4.0) 0.75)
		(defq c (vec2 (+ 0.3 (* 0.4 (pick d 5.0))) (+ 0.3 (* 0.4 (pick d 6.0))))
			half (vec2 (+ 0.1 (* 0.14 (pick d 7.0))) (+ 0.08 (* 0.14 (pick d 8.0))))
			up -1.0 in (inside (rect p c half) 0.012))
		(if (< (pick d 9.0) 0.45) (setq up 1.0))
		(setq h (+ h (* up 0.35 in)))
		(when (and (< up 0.0) (< (pick d 10.0) 0.5))
			(defq slots (+ 5.0 (floor (* 6.0 (pick d 11.0))))
				f (fract (* (/ (- (:y p) (- (:y c) (:y half))) (* 2.0 (:y half))) slots)))
			(setq h (- h (* 0.3 in (inside (rect (vec2 (:x p) f) (vec2 (:x c) 0.5) (vec2 (* (:x half) 0.85) 0.22)) 0.04))))))
	;bolts at the corners, or rivets round the edge
	(defq bolt_at (vec2 0.07 0.07) q (min p (- (vec2 1.0 1.0) p)))
	(if (< (pick d 12.0) 0.6)
		(setq h (+ h (* 0.3 (dome (length (- q bolt_at)) 0.022)))))
	(when (< (pick d 13.0) 0.3)
		(defq rq (vec2 (- (fract (* (:x p) 12.0)) 0.5) (:y q)))
		(if (< (:x q) (:y q)) (setq rq (vec2 (:x q) (- (fract (* (:y p) 12.0)) 0.5))))
		(setq h (+ h (* 0.2 (dome (length (* (- rq (vec2 0.045 0.0)) (vec2 1.0 0.083))) 0.012)))))
	;a pipe across, or a round hatch
	(if (< (pick d 14.0) 0.25)
		(setq h (+ h (* 0.5 (dome (abs (- (:y p) (+ 0.2 (* 0.6 (pick d 15.0))))) 0.045)))))
	(when (< (pick d 16.0) 0.2)
		(defq r (length (- p (vec2 0.5 0.5))))
		(setq h (- h (* 0.4 (- 1.0 (ease 0.0 0.01 (abs (- r 0.2))))))))
	;scratched shallow, as worn as it is
	(- h (* 0.06 wear (scratches p d))))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (* 0.5 (+ (:x screen) 1.0)) (* 0.5 (- 1.0 (:y screen))))
		cell (floor (* uv tiles)) d (+ (:x cell) (* tiles (:y cell))) p (fract (* uv tiles))
		;a pixel of the design, and the slopes either side
		px (/ 1.0 design_pixels)
		dx (/ (- (height (+ p (vec2 px 0.0)) d) (height (- p (vec2 px 0.0)) d)) (* 2.0 px))
		dy (/ (- (height (+ p (vec2 0.0 px)) d) (height (- p (vec2 0.0 px)) d)) (* 2.0 px))
		h (height p d) open (clamp (+ 1.0 (* 1.2 h)) 0.0 1.0)
		steep (clamp (/ (length (vec2 dx dy)) slope_most) 0.0 1.0)
		out (vec4 (+ 0.5 (* 0.5 (clamp (/ dx slope_most) -1.0 1.0))) (+ 0.5 (* 0.5 (clamp (/ dy slope_most) -1.0 1.0))) open 1.0))
	(when (kind-from which +sheet_paint)
		;the paint: mottled, a split plate's halves each its own, grime in
		;the hollows, worn bright where an edge stands up
		(defq tint (* (+ 0.9 (* 0.2 (noise2 (+ (* p 7.0) (vec2 d (* d 1.7)))))) (+ 0.92 (* 0.16 (pick d 17.0))))
			along (:y p) half_tint 1.0
			grime (mix 0.55 1.0 open) worn (* 0.25 steep (clamp (+ 1.0 h) 0.0 1.0))
			c (vec3 (* 0.5 tint half_tint grime)))
		(if (< (pick d 3.0) 0.5) (setq along (:x p)))
		(if (and (< (pick d 1.0) 0.55) (> along (+ 0.3 (* 0.4 (pick d 2.0))))) (setq c (* c (+ 0.9 (* 0.2 (pick d 18.0))))))
		(setq c (+ c (vec3 (* wear (+ worn (* 0.14 (scratches p d)))))))
		;warning stripes in a band
		(when (< (pick d 19.0) 0.15)
			(defq band (inside (- (abs (- (:y p) 0.86)) 0.05) 0.005) stripe 0.0)
			(if (> (fract (* (+ (:x p) (:y p)) 9.0)) 0.5) (setq stripe 1.0))
			(setq c (mix c (mix (vec3 0.06 0.05 0.03) (vec3 0.95 0.68 0.12) stripe) band)))
		(setq out (vec4 c 1.0)))
	out)
