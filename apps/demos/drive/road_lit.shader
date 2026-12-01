;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a pixel shader. It goes with road_vertex.shader.
;
; Tarmac, a little rough, a white line along each edge, the kerbs past
; them red and white in turn, and the start across it a chequer between
; two white lines; a bridge's deck and columns concrete, its parapets
; red and white blocks; and in a tunnel the road and its tube lit by its
; lamps, warm, brighter under each, and by the headlights, not the day.
; Its marks are made of how far along and across the road a place is,
; so they need no picture. Near the eye the tarmac is grained, its
; stones a speckle and its face tilted by their slope, stones on patches
; of them, each gone as a pixel there grows as wide as it, of how far
; off and how slant it is seen, so none shimmers; and the day shines off
; it a little, a sheen towards the sun.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun.shader")

(definput :vec3 sun daylight above haze eye)
;the headlights, where, which way, their right and up, and how much on
(definput :vec3 lamp lamp_way lamp_side lamp_up)
(definput :float lamps)
;half the road's width, how far along it the start is, and how long it is
(definput :float half start round)
;how much detail, (Detail) in app.lisp: how far the grain reaches, 1 all
;the way, less nearer, 0 none; and how much sheen, 1 all of it, 0 none
(definput :float grain_reach 1.0)
(definput :float sheen_on 1.0)
;the sun's map, lib/gpu/sun.inc: is it on, how many pixels across, and
;how much nearer the sun a face may be found than it is
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)

(defvarying :vec3 place facing marks)
(defvarying :float fade)
(defvarying :vec3 sun_at)

(defconst tarmac (vec3 0.22 0.23 0.25))
(defconst paint (vec3 0.92 0.92 0.90))
(defconst kerb_red (vec3 0.78 0.10 0.08))
(defconst concrete (vec3 0.60 0.58 0.54))
;the edge line, how far in from the edge and how wide; how long a kerb's
;block is; from how far to how far the marks fade to their mean, smaller
;than a pixel there, as they would sparkle; the start: how many rows of
;its chequer, how big a square, how wide the white line either side, and
;from how far to how far it fades, further than the other marks, to be
;seen coming
(defconst mark_near 60.0)
(defconst mark_far 220.0)
(defconst line_in 0.3)
(defconst line_wide 0.25)
(defconst kerb_block 1.5)
(defconst wall_block 3.0)
(defconst start_rows 3.0)
(defconst square 1.0)
(defconst start_line 0.3)
(defconst start_near 150.0)
;a tunnel: its lamps' colour, how far apart they are, how long a lamp is,
;of that, and how far from the arch's top across it reaches; the pool of
;light under one, of how far apart they are; the glow everywhere and the
;more under a lamp, and its colour
(defconst tunnel_lamp (vec3 1.0 0.92 0.7))
(defconst tunnel_apart 12.0)
(defconst tunnel_lamp_long 0.08)
(defconst tunnel_strip 0.6)
(defconst tunnel_pool_wide 0.35)
(defconst tunnel_glow 0.35)
(defconst tunnel_pool 0.5)
(defconst tunnel_colour (vec3 1.0 0.86 0.62))
(defconst start_far 400.0)

;the tarmac's grain: how wide a pixel is seen square on at a metre, how
;big a stone is and a patch of them, how far a slope is measured, how
;much it tilts the face and speckles it; and the sheen, how tight and
;how bright
(defconst pixel 0.0012)
(defconst stone 23.0)
(defconst patch 6.0)
(defconst grain_eps 0.01)
(defconst grain_tilt 0.012)
(defconst speckle 0.35)
(defconst sheen_tight 10.0)
(defconst sheen 0.10)

;how much of a grain of a size is left where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;the tarmac's grain at a place, stones on patches, as much of each as is
;kept
(defun grain :float (:vec2 p :float s w)
	(+ (* s (noise2 (* p stone))) (* w 0.7 (noise2 (* p patch)))))

;the face tilted by the slope of the grain across it
(defun grained :vec3 (:vec2 p :vec3 n :float s w)
	(defq gx (- (grain (+ p (vec2 grain_eps 0.0)) s w) (grain (- p (vec2 grain_eps 0.0)) s w))
		gz (- (grain (+ p (vec2 0.0 grain_eps)) s w) (grain (- p (vec2 0.0 grain_eps)) s w)))
	(normalize (- n (* (/ grain_tilt (* 2.0 grain_eps)) (vec3 gx 0.0 gz)))))

(defun main :vec4 (:vec2 frag)
	;in a tunnel a vertex's kind is its own and +inside more
	(defq kind (:z marks) inside (> kind 3.5))
	(if inside (setq kind (- kind 4.0)))
	(defq n (normalize facing) along (:x marks) across (abs (:y marks))
		colour (* tarmac (+ 0.9 (* 0.2 (noise2 (* (:xz place) 1.7)))))
		fine (ease mark_near mark_far (length (- place eye)))
		;how wide a pixel is here along the road, of how far off and how
		;slant, and how much of the stones and their patches is kept
		dist (length (- place eye))
		foot (/ (/ (* dist pixel) (max 0.02 (abs (dot (/ (- place eye) dist) n)))) (max grain_reach 0.0001))
		s (keep (/ 1.0 stone) foot) w (keep (/ 1.0 patch) foot))
	;the grain near the eye, its stones lighter and darker
	(when (and (> grain_reach 0.0) (> w 0.0))
		(setq n (grained (:xz place) n s w)
			colour (* colour (+ 1.0 (* s speckle (- (noise2 (* (:xz place) stone)) 0.5))))))
	(if (> kind 0.5)
		(progn
			(setq colour (* concrete (+ 0.9 (* 0.15 (noise2 (* (:xz place) 0.9))))))
			;a parapet, red and white blocks along it, their mean far off
			(if (> kind 1.5)
				(progn
					(if (< (fract (/ along (* 2.0 wall_block))) 0.5) (setq colour kerb_red) (setq colour paint))
					(setq colour (mix colour (* 0.5 (+ kerb_red paint)) fine)))))
		(progn
			;the edge lines, wider and fainter as they go off, as much paint
			(defq wide (+ line_wide (* fine 0.6)))
			(if (< (abs (- across (- half line_in))) (* wide 0.5))
				(setq colour (mix colour paint (/ line_wide wide))))
			;the kerbs, red and white blocks, their mean far off
			(if (> across half)
				(progn
					(if (< (fract (/ along (* 2.0 kerb_block))) 0.5) (setq colour kerb_red) (setq colour paint))
					(setq colour (mix colour (* 0.5 (+ kerb_red paint)) fine))))
			;the start, a chequer across the road between its edge lines, which
			;run on through it, its rows from its own edge, and a white line
			;along each side of it
			(defq d (- along start) band (* 0.5 start_rows square))
			(setq d (- d (* round (floor (+ (/ d round) 0.5)))))
			(when (and (< (abs d) (+ band start_line)) (< across (- half line_in (* line_wide 0.5))))
				(defq far (ease start_near start_far (length (- place eye))))
				(if (> (abs d) band)
					(setq colour paint)
					(if (< (fract (* 0.5 (+ (floor (/ (+ d band) square)) (floor (/ (+ (:y marks) half) square))))) 0.25)
						;its black written here: as a defconst, on Metal, the whole
						;band came out black, the white squares too; cause not found
						(setq colour paint) (setq colour (vec3 0.04 0.04 0.05))))
				(setq colour (mix colour (* 0.5 (+ paint tarmac)) far)))))
	(defq more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight)
	;in a tunnel lit by its lamps, and the headlights, not the day: a warm
	;glow everywhere, brighter under each lamp, and the lamps themselves
	;along the top of the arch
	(when inside
		(defq gap (abs (- (fract (/ along tunnel_apart)) 0.5)) under (- 1.0 (ease 0.0 tunnel_pool_wide gap))
			glow (+ tunnel_glow (* tunnel_pool under)))
		(if (and (> kind 0.5) (< across tunnel_strip) (< gap tunnel_lamp_long))
			(return (vec4 tunnel_lamp 1.0)))
		(return (vec4 (+ (* colour (* tunnel_colour glow)) (* colour more)) 1.0)))
	;a sheen of the day off it, towards the sun
	(defq shine 0.0 seen (sun-reach sun_at n sun sun_on sun_texels sun_bias))
	(when (and (> sheen_on 0.0) (> seen 0.0))
		(defq off (reflect (normalize (- place eye)) n))
		(setq shine (* sheen sheen_on seen (pow (max (dot off sun) 0.0) sheen_tight) (- 1.0 fade))))
	(vec4 (+ (lit-seen colour n sun light above haze fade more seen) (* light shine)) 1.0))
