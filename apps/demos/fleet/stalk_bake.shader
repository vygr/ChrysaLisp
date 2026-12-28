;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a face of the beanstalk, a pixel shader for
; ./bake_stalk.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture: one face of its six, 20 m across from the corner its
; climbers' track runs on to the corner its seam glows on, and 40 m
; along it, the stalk going on as it repeats. At the track's corner the
; linear motor: two magnetic rails, grooved, and the coils of the motor
; between them, a block every metre; then plates, two columns of them,
; bevelled, each of its own make by its hash, a vent, a hatch, bolts, a
; panel of warning stripes now and then, one in a few polished to a
; mirror; a channel between the columns with a bundle of pipes in it,
; clamped every 4 m; and at the seam's corner a channel for its glowing
; conduit. Bright, clean and pristine: no windows, and no wear or grime,
; nothing weathers in space.
; which, a +sheet, the bump, the slope across and along in the red and green, 1/2
; flat, and how shiny it is in the blue, 1 a mirror; or the paint,
; light metal, the rails polished steel, the coils copper, the pipes
; bright, a little darker in a groove or a hollow. The seam's glow is not here: ./stalk_mesh.shader
; lights it, and the beacons, as the clock goes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/sdf.shader")
(import "lib/gpu/shaders/kind.shader")
(import "lib/gpu/kinds.inc")

;the parts of the face: the rails, a plate, the pipes, and the seam's channel
(enums +stalk 0
	(enum rails plate pipes seam))

;a +sheet, the bump or the paint; the picture's size, pixels
(definput :float which)
(definput :vec2 pixels)

(defvarying :vec2 screen)

;the face, metres across and along; the slope that is the full red or
;green; where the rails' band ends, the pipes' channel, the seam's
(defconst face_wide 20.0 face_long 40.0 slope_most 3.0
	rails_end 3.6 pipes_from 9.7 pipes_to 11.5 seam_from 18.4)

;a number of a cell and a key, 0 to 1
(defun pick :float (:vec2 c :float k)
	(hash (+ (* (:x c) 17.31) (* (:y c) 61.7) (* k 3.71) 1.0)))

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

;which part of the face a place p is, metres, a +stalk
(defun part :float (:vec2 p)
	(if (< (:x p) rails_end) (return (float +stalk_rails)))
	(if (and (> (:x p) pipes_from) (< (:x p) pipes_to)) (return (float +stalk_pipes)))
	(if (> (:x p) seam_from) (return (float +stalk_seam)))
	(float +stalk_plate))

;the plate a place is on: its column and row, and where on it, 0 to 1
(defun plate_at :vec4 (:vec2 p)
	(defq left (< (:x p) pipes_from) x0 (if left rails_end pipes_to) x1 (if left pipes_from seam_from)
		row (floor (/ (:y p) 8.0)))
	(vec4 (if left 0.0 1.0) row (/ (- (:x p) x0) (- x1 x0)) (fract (/ (:y p) 8.0))))

;the height of the face at p, metres, 0 its fibre
(defun height :float (:vec2 p)
	(defq x (:x p) y (:y p) k (part p) h 0.0)
	(cond
		((kind-to k +stalk_rails)
			;the motor: a base plate, two rails grooved down their middles,
			;and the coils between, a block every metre
			(defq rail1 (abs (- x 0.9)) rail2 (abs (- x 2.5))
				rails (max (* 0.55 (inside (- rail1 0.28) 0.03)) (* 0.55 (inside (- rail2 0.28) 0.03)))
				groove (max (inside (- rail1 0.05) 0.02) (inside (- rail2 0.05) 0.02))
				coil (* (inside (- (abs (- x 1.7)) 0.42) 0.04) (inside (- (abs (- (fract y) 0.5)) 0.38) 0.03)))
			(setq h (+ 0.12 (* (inside (- x 3.3) 0.05) 0.06) (* rails (- 1.0 (* 0.4 groove))) (* 0.28 coil))))
		((kind-to k +stalk_plate)
			;a plate: bevelled to its seams, and of its make, a vent, a
			;hatch, a boss, bolts at its corners
			(defq at (plate_at p) c (:xy at) q (:zw at) w (* (- (if (< (:x c) 0.5) pipes_from seam_from) (if (< (:x c) 0.5) rails_end pipes_to)) 1.0)
				e (min (min (* (:x q) w) (* (- 1.0 (:x q)) w)) (min (* (:y q) 8.0) (* (- 1.0 (:y q)) 8.0))))
			(setq h (+ 0.1 (* 0.08 (pick c 1.0)) (* -0.1 (- 1.0 (ease 0.0 0.12 e)))))
			(defq make (pick c 2.0) m (* (vec2 (- (:x q) 0.5) (- (:y q) 0.5)) (vec2 w 8.0)))
			(cond
				((< make 0.3)
					;a vent: slots across in a recess
					(defq in (inside (rect m (vec2 0.0 0.0) (vec2 (* 0.3 w) 2.2)) 0.03))
					(setq h (- h (* 0.06 in) (* 0.06 in (inside (- (abs (- (fract (* (:y m) 2.5)) 0.5)) 0.2) 0.04)))))
				((< make 0.55)
					;a hatch: a rounded frame, its handle
					(defq r (rect m (vec2 0.0 0.0) (vec2 (* 0.25 w) 1.6)))
					(setq h (- h (* 0.04 (- 1.0 (ease 0.0 0.05 (abs (+ r 0.1))))))
						h (+ h (* 0.05 (inside (rect m (vec2 0.0 1.1) (vec2 0.3 0.06)) 0.02)))))
				((< make 0.75)
					;a boss, a box raised on the plate
					(setq h (+ h (* 0.18 (inside (rect m (vec2 (* 0.1 w) -1.0) (vec2 (* 0.2 w) 1.2)) 0.08))))))
			;bolts at the corners
			(defq b (min (* q (vec2 w 8.0)) (* (- (vec2 1.0) q) (vec2 w 8.0))))
			(setq h (+ h (* 0.05 (dome (length (- b (vec2 0.3 0.3))) 0.09)))))
		((kind-to k +stalk_pipes)
			;the pipes, three in a channel, a clamp over them every 4 m
			(defq mid (* 0.5 (+ pipes_from pipes_to))
				pipes (max (max (dome (abs (- x (- mid 0.55))) 0.26) (dome (abs (- x mid)) 0.3)) (dome (abs (- x (+ mid 0.55))) 0.22))
				clamp_at (inside (- (abs (- (fract (/ y 4.0)) 0.5)) 0.46) 0.005))
			(setq h (+ -0.15 (* 0.42 pipes) (* 0.12 clamp_at (inside (- (abs (- x mid)) 0.85) 0.03)))))
		(:t
			;the seam's channel, lipped, its conduit in it
			(defq lip (inside (- (abs (- x (+ seam_from 0.15))) 0.12) 0.03))
			(setq h (+ -0.12 (* 0.2 lip) (* 0.08 (dome (abs (- x 19.6)) 0.3))))))
	h)

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (* 0.5 (+ (:x screen) 1.0)) (* 0.5 (- 1.0 (:y screen))))
		p (* uv (vec2 face_wide face_long))
		;a pixel, metres, and the slopes either side
		px (/ face_long (:y pixels))
		dx (/ (- (height (+ p (vec2 px 0.0))) (height (- p (vec2 px 0.0)))) (* 2.0 px))
		dy (/ (- (height (+ p (vec2 0.0 px))) (height (- p (vec2 0.0 px)))) (* 2.0 px))
		h (height p)
		;how open: as high as the places round it, or lower
		round (* 0.25 (+ (height (+ p (vec2 0.3 0.0))) (height (- p (vec2 0.3 0.0)))
			(height (+ p (vec2 0.0 0.3))) (height (- p (vec2 0.0 0.3)))))
		open (clamp (+ 0.85 (* 4.0 (- h round)) (* 0.8 h)) 0.0 1.0)
		;how shiny: a plate polished to a mirror, one in a few, the rails
		;polished steel, the pipes a little, the rest the fibre's sheen
		k (part p) on_rail (max (inside (- (abs (- (:x p) 0.9)) 0.28) 0.03) (inside (- (abs (- (:x p) 2.5)) 0.28) 0.03))
		shine 0.08)
	(cond
		((kind-to k +stalk_rails) (setq shine (mix 0.15 0.75 on_rail)))
		((kind-to k +stalk_plate) (if (< (pick (:xy (plate_at p)) 5.0) 0.22) (setq shine 1.0)))
		((kind-to k +stalk_pipes) (setq shine 0.3)))
	(defq out (vec4 (+ 0.5 (* 0.5 (clamp (/ dx slope_most) -1.0 1.0))) (+ 0.5 (* 0.5 (clamp (/ dy slope_most) -1.0 1.0))) shine 1.0))
	(when (kind-from which +sheet_paint)
		;the paint, by part: the rails polished steel, the coils copper, the
		;plates each its own light grey, now and then striped, the pipes
		;bright, the seam's channel darker; a little darker in the hollows
		(defq c (vec3 0.5))
		(cond
			((kind-to k +stalk_rails)
				(setq c (mix (mix (vec3 0.62 0.63 0.66) (vec3 0.85 0.55 0.35) (inside (- (abs (- (:x p) 1.7)) 0.42) 0.04)) (vec3 0.93 0.94 0.97) on_rail)))
			((kind-to k +stalk_plate)
				(defq at (plate_at p) cell (:xy at) tint (+ 0.66 (* 0.12 (pick cell 3.0))))
				(setq c (vec3 tint (* tint 1.01) (* tint 1.04)))
				(when (< (pick cell 4.0) 0.12)
					(defq band (inside (- (abs (- (:w at) 0.85)) 0.06) 0.01) stripe 0.0)
					(if (> (fract (* (+ (:x p) (:y p)) 1.2)) 0.5) (setq stripe 1.0))
					(setq c (mix c (mix (vec3 0.06 0.05 0.03) (vec3 0.95 0.68 0.12) stripe) band))))
			((kind-to k +stalk_pipes) (setq c (vec3 0.82 0.84 0.88)))
			(:t (setq c (vec3 0.45 0.47 0.52))))
		(setq out (vec4 (min (* c (mix 0.7 1.0 open)) (vec3 1.0)) 1.0)))
	out)
