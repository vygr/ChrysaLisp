;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water's routes, the job a child of its farm does for the auto pilot: the
; line down the middle of a tunnel from one junction to the next, or over
; the reef. The app knows the curve a tunnel is carved round, field.shader,
; but the open water of it is moved by the warp that winds the caves, so a
; child samples the curve every unit and moves each place to the middle of
; the tunnel there: up the slope of the field across the tunnel, as the
; field is near enough the distance to the rock, so the place is as far
; from the rock as it can be. Over the reef a place is lifted over the rock
; it runs into, up to the highest a line may go; a leg with rock that high
; on it is blocked, and the auto pilot goes another way. The line is
; smoothed, and the auto pilot swims along it and looks along it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/gpu/vp.inc")
(import "lib/nav/path.inc")

(defun doubles-str (v)
	; (doubles-str doubles) -> str
	;the bytes of a doubles, to send in a message, every bit kept, for
	;places in the world that stay doubles, not a mesh's singles,
	;(shader-verts-str); (push (doubles) str) is the doubles again
	(defq n (* (length v) +long_size) out (str-alloc n))
	(if (> n 0) (obj-set out +str_data n v))
	out)

;module
(env-push)

;how far apart the places of a line are, how many steps a place takes to
;the middle and how far each at most, how far it looks across for the
;slope; how far over the rock a line over the reef keeps, how far it is
;lifted a step and how many steps at most, the highest it may go, how many
;places either side a place is as high as and how often it is smoothed,
;and lower than any line; how far
;into the open water it must be there for a leg not to be blocked, and how
;far apart the places it looks at for that are
(defq +line_step +double_1 +centre_steps 8 +centre_most +double_1/2 +slope_across +double_1/5
	+over_rock +double_4 +lift_step +double_1/2 +lift_steps 48 +line_top (n2d 25)
	+hold 4 +line_bottom (n2d -1000)
	+top_clear +double_2 +block_step +double_2)

(defun route-funcs ()
	; (route-funcs) -> funcs
	;the field's native functions a child makes the once and keeps
	(defq field (shader-load "apps/demos/water/field.shader"))
	(list (shader-vp-func field 'water) (shader-vp-func field 'warp)))

(defun route-line (funcs pts cave)
	; (route-line funcs pts cave) -> doubles
	;the line along a tunnel through pts, a junction, the middle of its
	;curve and the next junction, moved to the middle of the open water; or
	;over the reef, lifted over the rock; its places one after another
	(bind '(water warp) funcs)
	(defq line (nav-path-resample pts +line_step))
	(cond
		(cave
			;each place where the warp puts the open water, then up the slope
			;of the field across the line, the way along it taken out
			(setq line (map (# (nums-sub %0 (warp %0))) line))
			(setq line (map (lambda (p)
					(defq along (nav-path-way-at line (!)))
					(times +centre_steps
						(defq h (water p) e +slope_across
							g (doubles (- (water (nums-add p (doubles e +double_0 +double_0))) h)
								(- (water (nums-add p (doubles +double_0 e +double_0))) h)
								(- (water (nums-add p (doubles +double_0 +double_0 e))) h))
							g (nums-sub g (nums-scale along (nums-dot g along))) gg (nums-dot g g))
						(if (> gg +double_0)
							(setq p (nums-add p (nums-scale g (/ (min +centre_most (+ +double_1/10 (* (abs h) +double_1/2))) (sqrt gg)))))))
					p)
				line))
			(apply (const cat) (nav-path-smooth line 2)))
		(:t ;over the reef, lifted over the rock, and never to the surface;
			;then each as high as the highest near it needs, and smoothed,
			;so it holds its height over the bumps of the seabed and never
			;dips under what it clears
			(defq high (map (lambda (p)
					(defq p (cat p))
					(times +lift_steps (if (< (water p) +over_rock) (elem-set p 1 (+ (second p) +lift_step))))
					(min (second p) +line_top))
				line) n (length line))
			(setq line (map (lambda (p)
					(defq i (!) p (cat p))
					(elem-set p 1 (reduce! max (list high) +line_bottom (max 0 (- i +hold)) (min n (+ i +hold 1))))
					p)
				line))
			(setq line (nav-path-smooth line +hold))
			(apply (const cat) line))))

(defun route-blocked? (water pts)
	; (route-blocked? water pts) -> :t | :nil
	;is a leg over the reef through pts blocked, rock as high as a line may
	;go anywhere on it, so no line lifted over the rock gets by
	(defq out :nil)
	(each (lambda (a b)
			(defq ab (nums-sub b a) n (max 1 (n2i (/ (sqrt (nums-dot ab ab)) +block_step))))
			(each! (lambda ()
					(unless out
						(defq p (nums-add a (nums-scale ab (/ (n2d (!)) (n2d n)))))
						(elem-set p 1 +line_top)
						(if (< (water p) +top_clear) (setq out :t))))
				'() 0 (inc n)))
		(slice pts 0 -2) (slice pts 1 -1))
	out)

;module
(export-symbols '(route-funcs route-line route-blocked?))
(env-pop)
