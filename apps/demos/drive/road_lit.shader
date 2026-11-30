;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a pixel shader. It goes with road_vertex.shader.
;
; Tarmac, a little rough, a white line along each edge, the kerbs past
; them red and white in turn, and the start across it a chequer between
; two white lines; a bridge's deck and columns concrete, its parapets
; red and white blocks; and in a tunnel the road and its tube lit by its
; lamps, warm, brighter under each, and by the headlights, not the day.
; Its marks are made of how far along and across the road a place is,
; so they need no picture.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput sun :vec3)
(definput daylight :vec3)
(definput above :vec3)
(definput haze :vec3)
(definput eye :vec3)
;the headlights, where, which way, their right and up, and how much on
(definput lamp :vec3)
(definput lamp_way :vec3)
(definput lamp_side :vec3)
(definput lamp_up :vec3)
(definput lamps :float)
;half the road's width, how far along it the start is, and how long it is
(definput half :float)
(definput start :float)
(definput round :float)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying marks :vec3)
(defvarying fade :float)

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

(defun main :vec4 ((frag :vec2))
	;in a tunnel a vertex's kind is its own and +inside more
	(defq kind (:z marks) inside (> kind 3.5))
	(if inside (setq kind (- kind 4.0)))
	(defq n (normalize facing) along (:x marks) across (abs (:y marks))
		colour (* tarmac (+ 0.9 (* 0.2 (noise2 (* (:xz place) 1.7)))))
		fine (ease mark_near mark_far (length (- place eye))))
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
	(vec4 (lit colour n sun light above haze fade more) 1.0))
