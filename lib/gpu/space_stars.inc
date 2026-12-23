;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space's stars, drawn by the sky's bake, bake_space_sky.lisp, and kept only in
; the sky's one map, lib/gpu/data/space_sky.cpm: a map of all of the sky as the nebula's
; but of the size they are seen at, 11 pixels a degree, black but for them,
; added over the nebula there. At random, so a bake is new stars.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/lisp.inc")
(import "./space_sky.inc")
(import "./star.inc")

;how wide the galaxy's band is, and how many stars off it and in it
(defq +band_wide (n2d 0.3) +off_band (n2d 0.45) +in_band (n2d 0.55))

;the stars, a map of all of the sky as the nebula's but of the size they
;are seen at, 11 pixels a degree, black but for them: so they are sharp,
;and it packs small. Each is drawn where a way at random is, as many to an
;area of sky anywhere, and stretched across as much as the map stretches
;the sky there, so it is round on the sky; one near the map's edge is
;drawn on the other edge too, where the sky goes on
(defq +stars_w 4096 +stars_h 2048
	+stars_faint 26000 +stars_middling 1600 +stars_bright 170)


(defun star-draw (fn x reach)
	; (star-draw fn x reach)
	;fn draws a star at x across the map, and again a map's width over if it
	;reaches past an edge
	(fn x)
	(if (< (- x reach) +double_0) (fn (+ x (n2d +stars_w))))
	(if (> (+ x reach) (n2d +stars_w)) (fn (- x (n2d +stars_w)))))

(defun star-at (pu pv bright_band)
	; (star-at pu pv bright_band) -> (x y stretch way lon lat)
	;a way at random, as many to an area of sky anywhere, more of them in
	;the galaxy's band if bright_band; where it is on the map, pu and pv its
	;pixels to a radian, and how much the map stretches the sky across there
	(defq found :nil)
	(until found
		(defq y (- (* +double_2 (rnd-unit)) +double_1) cl (sqrt (- +double_1 (* y y)))
			lon (* +double_2pi (- (rnd-unit) +double_1/2))
			way (doubles (* cl (sin lon)) y (* (neg cl) (cos lon)))
			band (- +double_1 (min +double_1 (/ (abs (nums-dot way band_pole)) +band_wide))))
		(if (or (not bright_band) (< (rnd-unit) (+ +off_band (* +in_band band))))
			(setq found (list (n2d (path-angle (n2q cl) (n2q y))) lon way cl))))
	(bind '(lat lon way cl) found)
	(list (* pu (+ lon +double_pi)) (* pv (- +double_hpi lat))
		(/ +double_1 (max cl +double_1/20)) way lon lat))

(defun stars-draw ()
	; (stars-draw) -> canvas
	(defq canvas (Canvas +stars_w +stars_h)
		pu (/ (n2d +stars_w) +double_2pi) pv (/ (n2d +stars_h) +double_pi)
		diagonal (vec-norm (nums-add pillars_across pillars_up)))
	(.-> canvas (:set_canvas_flags +canvas_flag_antialias) (:fill 0xff000000))
	;the faint, many, a pixel or so
	(times +stars_faint
		(bind '(x y stretch &ignore) (star-at pu pv :t))
		(defq k (rnd-unit) warm (rnd-unit))
		(star-draw (lambda (x) (star-faint canvas x y stretch k warm)) x (* (+ +faint_least +double_1/2) stretch)))
	;the middling, a little bigger and a glow round them
	(times +stars_middling
		(bind '(x y stretch &ignore) (star-at pu pv :t))
		(defq k (rnd-unit) warm (rnd-unit))
		(star-draw (lambda (x) (star-middling canvas x y stretch k warm)) x (* +middling_glow_size stretch)))
	;the bright, Hubble's, their spikes on the Pillars' diagonals laid on
	;the sky where each is
	(times +stars_bright
		(bind '(x y stretch way lon lat) (star-at pu pv :nil))
		(defq k (rnd-unit) warm (rnd-unit) long (star-spike k (rnd-unit))
			t1 (vec-norm (nums-sub diagonal (nums-scale way (nums-dot diagonal way))))
			t2 (vec-cross-3d way t1)
			east (doubles (cos lon) +double_0 (sin lon))
			north (doubles (* (neg (sin lat)) (sin lon)) (cos lat) (* (sin lat) (cos lon)))
			;each spike's way across and down the map, a pixel of sky long
			spikes (map (lambda (t) (list (* (nums-dot t east) stretch) (neg (nums-dot t north))))
				(list t1 t2 (nums-scale t1 +double_-1) (nums-scale t2 +double_-1))))
		(star-draw (lambda (x) (star-bright canvas x y stretch k warm long spikes)) x (* long stretch)))
	canvas)
