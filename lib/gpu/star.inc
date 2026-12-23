;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A star drawn on a canvas, faint, middling or bright, blue white to warm,
; as Hubble has them: a dot, a dot and its glow, or a core in rings of glow
; with four spikes. Of the sky's map, ./space_stars.inc, stretched across
; there as the map stretches the sky, and of a flat view of stars,
; (stars-view), as an app has behind its name, ./app_view.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/lisp.inc")
(import "lib/consts/numbers.inc")
(import "lib/math/random.inc")

;module
(env-push)

;the most of a colour's channel; a faint star's least size and its
;brightness; a middling one's glow, how bright and its
;size, and the star, how bright, the least and the spread, and its size;
;a bright one's spikes, how long, the least and the spread, of the least
;and the spread of a part, its halo, glow, ring and core, the least of its
;ring, its spikes' width and their brightness
(defq +channel_most (n2d 255) +faint_least (n2d 0.4) +faint_bright (n2d 0.75) +middling_glow (n2d 0.12)
	+middling_glow_size (n2d 2.6) +middling_least (n2d 0.6) +middling_spread (n2d 0.4)
	+middling_size (n2d 1.1) +spike_least +double_8 +spike_spread (n2d 34)
	+spike_least_part (n2d 0.35) +spike_spread_part (n2d 0.65) +bright_halo +double_9
	+bright_glow +double_5 +bright_ring (n2d 2.6) +bright_ring_least (n2d 0.6)
	+bright_core (n2d 1.4) +spike_wide (n2d 0.7) +spike_bright (n2d 0.45))


;the colours a faint, a middling and a bright star are between
(defq star_faint_hues (list (list (const (n2d 0.72)) (const (n2d 0.82)) +double_1) (list +double_1 (const (n2d 0.86)) (const (n2d 0.68))))
	star_middling_hues (list (list (const (n2d 0.8)) (const (n2d 0.87)) +double_1) (list +double_1 (const (n2d 0.84)) (const (n2d 0.66))))
	star_bright_hues (list (list +double_1 (const (n2d 0.93)) (const (n2d 0.82))) (list +double_1 (const (n2d 0.72)) (const (n2d 0.55)))))

;a flat view's stars, how many pixels of it to each, the sky's map's own,
;and its spikes' ways, across and down
(defq +view_faint 320 +view_middling 5200 +view_bright 49000
	star_spikes (map (lambda ((x y)) (list (n2d x) (n2d y))) '((0.6 0.8) (0.8 -0.6) (-0.6 -0.8) (-0.8 0.6))))

;the corners of an eight sided ellipse of radius 1, sine and cosine
(defq star_corners (map (lambda (i) (defq a (/ (* +double_2pi (n2d i)) +double_8)) (list (sin a) (cos a)))
	'(0 1 2 3 4 5 6 7)))

(defun star-shape (cx cy rx ry)
	; (star-shape cx cy rx ry) -> path
	;an ellipse of eight sides, enough for a dot a pixel or two across
	(defq out (path))
	(each (lambda ((s c)) (push out (n2q (+ cx (* rx s))) (n2q (+ cy (* ry c))))) star_corners)
	out)

(defun star-argb (rgb a)
	; (star-argb (r g b) a) -> argb
	(+ (<< (max 0 (min 255 (n2i (* a +channel_most)))) 24)
		(reduce (lambda (v c) (+ (<< v 8) (max 0 (min 255 (n2i (* c +channel_most)))))) rgb 0)))

(defun star-mix (a b t)
	(map (lambda (x y) (+ x (* t (- y x)))) a b))

(defun star-dot (canvas x y stretch r argb)
	; (star-dot canvas x y stretch r argb)
	;a round dot of the sky, r pixels, stretched across
	(.-> canvas (:set_color argb)
		(:fpoly 0.0 0.0 +winding_none_zero (list (star-shape x y (* r stretch) r)))))

(defun star-faint (canvas x y stretch k warm)
	; (star-faint canvas x y stretch k warm)
	;a pixel or so, k 0 to 1 how bright, warm 0 to 1 how warm
	(star-dot canvas x y stretch (+ +faint_least (* +double_1/2 k))
		(star-argb (star-mix (first star_faint_hues) (second star_faint_hues) warm) (+ +double_1/4 (* +faint_bright k k)))))

(defun star-middling (canvas x y stretch k warm)
	; (star-middling canvas x y stretch k warm)
	;a little bigger, and a glow round it
	(defq colour (star-mix (first star_middling_hues) (second star_middling_hues) warm))
	(star-dot canvas x y stretch +middling_glow_size (star-argb colour +middling_glow))
	(star-dot canvas x y stretch +middling_size (star-argb colour (+ +middling_least (* +middling_spread k)))))

(defun star-spike (k part)
	; (star-spike k part) -> pixels
	;how long a bright one's spikes are, of many lengths, part 0 to 1
	(* (+ +spike_least (* +spike_spread k)) (+ +spike_least_part (* +spike_spread_part part))))

(defun star-bright (canvas x y stretch k warm long spikes)
	; (star-bright canvas x y stretch k warm long spikes)
	;a core, rings of glow, and spikes so long that thin to nothing, each
	;its way across and down, (dx dy), a pixel of sky long
	(defq colour (star-mix (first star_bright_hues) (second star_bright_hues) warm))
	(each (lambda ((r a)) (star-dot canvas x y stretch r (star-argb colour a)))
		(list (list (* +bright_halo (+ +double_1/2 k)) +double_1/20)
			(list (* +bright_glow (+ +double_1/2 k)) +double_1/10)
			(list (* +bright_ring (+ +bright_ring_least k)) +double_1/4)
			(list +bright_core +double_1)))
	(each (lambda ((dx dy))
			(defq tx (+ x (* dx long)) ty (+ y (* dy long))
				wide +spike_wide nx (* (neg dy) wide) ny (* dx wide (/ +double_1 stretch)))
			(. canvas :set_linear (n2q x) (n2q y) (n2q tx) (n2q ty)
				(list (list 0.0 (star-argb colour (+ +spike_bright (* +double_1/2 k))))
					(list 1.0 (star-argb colour +double_0))))
			(. canvas :fpoly 0.0 0.0 +winding_none_zero (list (path (n2q (+ x nx)) (n2q (+ y ny))
				(n2q tx) (n2q ty) (n2q (- x nx)) (n2q (- y ny))))))
		spikes))

(defun stars-view (canvas w h seed)
	; (stars-view canvas w h seed)
	;a flat view of stars over a canvas w by h, as many to an area as the
	;sky's map has, the same of the same seed, so a view drawn again has
	;them where they were
	(defq area (* w h) wide (n2d w) tall (n2d h)
		pick (lambda () (bind '(r s) (rnd-next seed)) (setq seed s) r))
	(times (/ area +view_faint) (star-faint canvas (* wide (pick)) (* tall (pick)) +double_1 (pick) (pick)))
	(times (/ area +view_middling) (star-middling canvas (* wide (pick)) (* tall (pick)) +double_1 (pick) (pick)))
	(times (/ area +view_bright)
		(defq k (pick))
		(star-bright canvas (* wide (pick)) (* tall (pick)) +double_1 k (pick) (star-spike k (pick)) star_spikes)))

;module
(export-symbols '(star_corners star_faint_hues star_middling_hues star_bright_hues star_spikes
	+faint_least +middling_glow_size
	star-shape star-argb star-mix star-dot star-faint star-middling star-spike star-bright stars-view))
(env-pop)
