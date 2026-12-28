;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a pixel shader. It goes with road_vertex.shader.
;
; Tarmac, a little rough, a white line along each edge, the kerbs past
; them red and white in turn, and the start across it a chequer between
; two white lines; a bridge's deck and columns concrete, its parapets
; red and white blocks; a trap's gravel; a stand's crowd and its aisles'
; black rubber; and in a tunnel the road and its tube lit by its lamps,
; warm, brighter under each, and by the headlights, not the day.
; Its marks are made of how far along and across the road a place is,
; so they need no picture. Near the eye the tarmac is grained, its
; stones a speckle and its face tilted by their slope, stones on patches
; of them, each gone as a pixel there grows as wide as it, of how far
; off and how slant it is seen, so none shimmers; and the day shines off
; it a little, a sheen towards the sun.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun.shader")
(import "apps/demos/drive/near.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/drive/kinds.inc")

;the day's light and where the eye is; and the headlights, where, which
;way, their right and up
(definput :vec3 sun daylight above haze eye lamp lamp_way lamp_side lamp_up)
;how much the headlights are on; half the road's width, how far along it
;the start is, and how long it is; the grid behind the start: how many
;slots, how far back the first is, how far apart they are, and how far
;across the first is; and the cars' map, near.shader, on or not, how many
;pixels across, its bias
(definput :float lamps half start round grid_slots grid_front grid_gap grid_side near_on near_texels near_bias fine_texels fine_bias)
;how much detail, (Detail) in app.lisp: how far the grain reaches, 1 all
;the way, less nearer, 0 none; and how much sheen, 1 all of it, 0 none
(definput :float grain_reach 1.0)
(definput :float sheen_on 1.0)
;the sun's map, lib/gpu/sun.inc: is it on, how many pixels across, and
;how much nearer the sun a face may be found than it is
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)

(defvarying :vec3 place facing marks sun_at near_at fine_at)
(defvarying :float fade)

(defconst tarmac (vec3 0.22 0.23 0.25) paint (vec3 0.92 0.92 0.90)
	kerb_red (vec3 0.78 0.10 0.08) concrete (vec3 0.60 0.58 0.54)
	gravel (vec3 0.76 0.70 0.56))
;a crowd: how wide a seat is, how many of them are empty; a shirt's
;darkest, how much brighter each of red, green and blue may be; from how
;far to how far the people fade to their mean, smaller than a pixel there
(defconst crowd_seat 0.55 crowd_empty 0.12 crowd_dark (vec3 0.12 0.11 0.10)
	crowd_bright 0.7 crowd_mean (vec3 0.36 0.34 0.32) crowd_near 40.0
	crowd_far 140.0)
(defconst aisle_rise 0.4) ;half of chunk.inc +stand_rise
(defconst aisle_nose 0.05)
;the aisles' rubber, the tyres', car_lit.shader
(defconst rubber (vec3 0.03 0.029 0.028))
;the edge line, how far in from the edge and how wide; how long a kerb's
;block is; from how far to how far the marks fade to their mean, smaller
;than a pixel there, as they would sparkle; the start: how many rows of
;its chequer, how big a square, how wide the white line either side, and
;from how far to how far it fades, further than the other marks, to be
;seen coming
(defconst mark_near 60.0 mark_far 220.0 line_in 0.3 line_wide 0.25
	kerb_block 1.5 wall_block 3.0 start_rows 3.0 square 1.0 start_line 0.3
	start_near 150.0)
;a slot of the grid: how far ahead of the place the app gives it its bar
;is, behind it as the cars stand, how many rows of its chequer, how big a
;square, and
;how far either side of the slot it reaches; its box's sides, lines back
;from the bar's ends: how long and how wide
(defconst grid_nose -3.6 grid_rows 2.0 grid_square 0.5 grid_wide 1.25
	grid_box 4.5 grid_line 0.06)
;a tunnel: its lamps' colour, how far apart they are, how long a lamp is,
;of that, and how far from the arch's top across it reaches; the pool of
;light under one, of how far apart they are; the glow everywhere and the
;more under a lamp, and its colour
(defconst tunnel_lamp (vec3 1.0 0.92 0.7) tunnel_apart 12.0
	tunnel_lamp_long 0.08 tunnel_strip 0.6 tunnel_pool_wide 0.35
	tunnel_glow 0.35 tunnel_pool 0.5 tunnel_colour (vec3 1.0 0.86 0.62)
	start_far 400.0)

;the tarmac's grain: how wide a pixel is seen square on at a metre, how
;big a stone is and a patch of them, how far a slope is measured, how
;much it tilts the face and speckles it; and the sheen, how tight and
;how bright
(defconst pixel 0.0012 stone 23.0 patch 6.0 grain_eps 0.01 grain_tilt 0.012
	speckle 0.35 sheen_tight 10.0 sheen 0.10)

;how much of a grain of a size is left where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;the tarmac's grain at a place, stones on patches, as much of each as is
;kept
(defun grain :float (:vec2 p :float s w)
	(+ (* s (noise2 (* p stone))) (* w 0.7 (noise2 (* p patch)))))

;a crowd on a stand's steps at a place, along the road: each seat a
;person or empty, of their seat and their row, sat on the tread below a
;riser and seen before it, a shirt's body, rounder at the shoulders, a
;head, its hair over its face; on a tread, seen from over it, their lap
;and the back of their shirt. On a riser across is how far up it, on a
;tread how far back from its front
(defun seated :vec3 (:vec3 at way :float along across)
	(defq ny (:y way) base (:y at))
	(if (< ny 0.5) (setq base (- base across)))
	(defq who (vec2 (floor (/ along crowd_seat)) (floor (+ (* base 1.25) 0.5)))
		x (* (- (fract (/ along crowd_seat)) 0.5) crowd_seat)
		r0 (lattice2 who) r1 (lattice2 (+ who (vec2 17.0 3.0)))
		r2 (lattice2 (+ who (vec2 5.0 29.0))) r3 (lattice2 (+ who (vec2 41.0 11.0)))
		seat (* concrete 0.45)
		shirt (+ crowd_dark (* crowd_bright (vec3 (floor (* 1.99 r1)) (floor (* 1.99 r2)) (floor (* 1.99 r3)))))
		skin (mix (vec3 0.93 0.74 0.60) (vec3 0.40 0.27 0.18) r3)
		hair (mix (vec3 0.07 0.05 0.04) (vec3 0.55 0.40 0.22) (* r2 r2))
		legs (mix (vec3 0.10 0.12 0.20) (vec3 0.32 0.30 0.28) r1)
		wide (+ 0.18 (* 0.05 r2)) tall (+ 0.38 (* 0.10 r3)) head (+ 0.085 (* 0.02 r1))
		mid (+ tall 0.05 head) q (/ (abs x) wide))
	(if (< r0 crowd_empty) (return seat))
	(when (> ny 0.5)
		(if (and (< (abs x) (* 0.6 wide)) (> across 0.7) (< across 1.35)) (return legs))
		(if (and (< (abs x) wide) (>= across 1.35)) (return shirt))
		(return seat))
	(if (and (< q 1.0) (< across (- tall (* 0.1 q q q q)))) (return shirt))
	(defq up (- across mid))
	(when (< (length (vec2 x up)) head)
		(if (> up (* 0.2 head)) (return hair))
		(return skin))
	seat)

;the face tilted by the slope of the grain across it
(defun grained :vec3 (:vec2 p :vec3 n :float s w)
	(defq gx (- (grain (+ p (vec2 grain_eps 0.0)) s w) (grain (- p (vec2 grain_eps 0.0)) s w))
		gz (- (grain (+ p (vec2 0.0 grain_eps)) s w) (grain (- p (vec2 0.0 grain_eps)) s w)))
	(normalize (- n (* (/ grain_tilt (* 2.0 grain_eps)) (vec3 gx 0.0 gz)))))

(defun main :vec4 (:vec2 frag)
	;in a tunnel a vertex's kind is its own and +road_inside more
	(defq kind (:z marks) inside (kind-from kind +road_inside))
	(if inside (setq kind (- kind (float +road_inside))))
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
	(if (kind-from kind +road_kind_concrete)
		(progn
			(setq colour (* concrete (+ 0.9 (* 0.15 (noise2 (* (:xz place) 0.9))))))
			;a parapet, red and white blocks along it, their mean far off; a
			;trap's gravel, in patches; a crowd on a stand's steps, (seated),
			;their mean far off; an aisle's steps, rubber treads on concrete
			;risers, a white strip along each step's edge against wear, over
			;its riser's top and its tread's front
			(if (kind-from kind +road_kind_rubber)
				(progn
					(defq aisle_up (:y (normalize facing)))
					(if (> aisle_up 0.5) (setq colour rubber))
					(if (or (and (> aisle_up 0.5) (< across aisle_nose)) (and (< aisle_up 0.5) (> across (- aisle_rise aisle_nose))))
						(setq colour paint)))
			(if (kind-from kind +road_kind_crowd)
				(setq colour (mix (seated place (normalize facing) along across)
					crowd_mean (ease crowd_near crowd_far dist)))
			(if (kind-from kind +road_kind_gravel)
				(setq colour (* gravel (+ 0.85 (* 0.3 (noise2 (* (:xz place) 2.3))))))
				(if (kind-from kind +road_kind_painted)
					(progn
						(if (< (fract (/ along (* 2.0 wall_block))) 0.5) (setq colour kerb_red) (setq colour paint))
						(setq colour (mix colour (* 0.5 (+ kerb_red paint)) fine))))))))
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
				(setq colour (mix colour (* 0.5 (+ paint tarmac)) far)))
			;the grid behind it, a chequered bar across each slot just ahead
			;of where its car's nose is, the first a side of the road, the
			;next the other: across as the app has it, the other way to the
			;marks
			(defq g (- along start) gy (- 0.0 (:y marks)))
			(setq g (- g (* round (floor (+ (/ g round) 0.5)))))
			(defq at_slot (/ (- grid_nose grid_front g) grid_gap) slot (floor (+ at_slot 0.5))
				off (* (- at_slot slot) grid_gap) side grid_side gband (* 0.5 grid_rows grid_square))
			(if (> (fract (* slot 0.5)) 0.25) (setq side (- 0.0 grid_side)))
			(when (and (> slot -0.5) (< slot grid_slots) (< (abs off) gband) (< (abs (- gy side)) grid_wide))
				(defq gfar (ease start_near start_far (length (- place eye))))
				(if (< (fract (* 0.5 (+ (floor (/ (+ off gband) grid_square)) (floor (/ (- gy side) grid_square))))) 0.25)
					(setq colour paint) (setq colour (vec3 0.04 0.04 0.05)))
				(setq colour (mix colour (* 0.5 (+ paint tarmac)) gfar)))
			;and its box's sides, a line back from each end of the bar as
			;long as its car and more, of the slot whose bar is ahead
			(defq bslot (floor at_slot) boff (* (- at_slot bslot) grid_gap) bside grid_side)
			(if (> (fract (* bslot 0.5)) 0.25) (setq bside (- 0.0 grid_side)))
			(when (and (> bslot -0.5) (< bslot grid_slots) (> boff gband) (< boff (+ gband grid_box))
					(< (abs (- (abs (- gy bside)) grid_wide)) grid_line))
				(setq colour (mix paint (* 0.5 (+ paint tarmac)) (ease start_near start_far (length (- place eye))))))))
	(defq more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight)
	;in a tunnel lit by its lamps, and the headlights, not the day: a warm
	;glow everywhere, brighter under each lamp, and the lamps themselves
	;along the top of the arch
	(when inside
		(defq gap (abs (- (fract (/ along tunnel_apart)) 0.5)) under (- 1.0 (ease 0.0 tunnel_pool_wide gap))
			glow (+ tunnel_glow (* tunnel_pool under)))
		(if (and (kind-from kind +road_kind_concrete) (< across tunnel_strip) (< gap tunnel_lamp_long))
			(return (vec4 tunnel_lamp 1.0)))
		(return (vec4 (+ (* colour (* tunnel_colour glow)) (* colour more)) 1.0)))
	;a sheen of the day off it, towards the sun
	(defq shine 0.0 seen (* (sun-reach sun_at n sun sun_on sun_texels sun_bias)
		(cars-reach near_at fine_at n sun near_on near_texels near_bias fine_texels fine_bias)))
	(when (and (> sheen_on 0.0) (> seen 0.0))
		(defq off (reflect (normalize (- place eye)) n))
		(setq shine (* sheen sheen_on seen (pow (max (dot off sun) 0.0) sheen_tight) (- 1.0 fade))))
	(vec4 (+ (lit-seen colour n sun light above haze fade more seen) (* light shine)) 1.0))
