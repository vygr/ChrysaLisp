;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A level, a pixel shader, for level_vertex.shader.
;
; Every picture of the level is a box of the one atlas, bake.inc, its
; pixels each an index of the palette, blue, and 255 green where there
; is a pixel. Where a pixel is in its box goes on past the box, so the
; box repeats: a wall's texture along it and up it, a flat over the
; floor.
;
; How lit it is is a row of the palette's maps to darker, the colormap,
; a picture 256 across of the colour each index is in each of 34 maps,
; the first all of it: the darker the sector and the further off, the
; further down, by the game's own rule, so it is banded as the game had
; it. A sector's light of 0 to 255 is a step of 16, each 4 maps down
; from the 15th, the brightest at the top; and so many maps less for
; how near, 1280 over how far, as the game drew a screen 320 across.
;
; The sky is not where it is: its texture is wrapped round the eye four
; times, the horizon at its 100th row, as far down it as the screen's
; height of 200 the game had, at the lens of a screen 320 across. Above
; its top, which the eye sees looking up, and a frame taller than the
; game's, it goes over a few rows into the colour its top row has most,
; sky_top, an index of the palette, and is that on up; and below its
; bottom, the same, into sky_bottom, its bottom row's.
; A picture of a turn of them, a flat of nukage or a fall of water,
; has its box the first of them, the rest one after another down the
; atlas, a new one each 8 of the game's 35 tics a second. A sector's
; light goes dark now and then, blinks quickly or slowly, or glows up
; and down, from its light to its darkest. A wall's texture may slide
; along it, so many of its pixels a second. A spectre, a shadow, its fx
; +effect_shadow, is dark, and half its pixels gone, others each of the game's tics, so
; it shimmers.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "apps/games/loom/kinds.inc")

(deftexture atlas)
(deftexture palette)

;the size of the atlas, and the eye
(definput :vec2 atlas_size)
(definput :vec3 eye)
;seconds since the level began, the colours over the sky and under, and
;the powers the player has: light made full, the brightest of the maps,
;and invulnerable, the map of it, the 33rd, its picture grey and pale
(definput :float time sky_top sky_bottom amp invul)

(defvarying :vec3 place)
(defvarying :vec2 at)
(defvarying :vec4 frame)
(defvarying :float lit sky frames dark fx slide clip)

;the maps of the palette, the darkest of light, the steps of light and the
;maps a step, how many maps nearness takes off, the sky's turn and
;its horizon, a pixel less than a box's edge, and an index's middle
(defconst maps 34.0 darkest 31.0 steps 16.0 step_maps 4.0 near 1280.0
	sky_turn 162.9747 sky_horizon 100.0 sky_lens 160.0 sky_fade 24.0 inside 0.01 half 0.5 invul_map 32.0)
;pictures of a turn a second; a quick blink's and a slow one's time and
;how much of it lit, a glow's time, how often a light that goes dark now
;and then may, and how much of the time it is
(defconst turns 4.375 quick 0.5714 slow 1.1429 blink_lit 0.1429 glow 1.6 flick 8.0 flick_dark 0.2)
;a shadow's fx, from past all of a sector's, how many maps darker it is, the game's tics a second, and
;the mix of a pixel's place for its hash
(defconst shadow_fx (- (float +effect_size) 0.5) shadow_maps 20.0 tics 35.0 hash_x 12.9898 hash_y 78.233)

(defun hash :float (:float n)
	(fract (* (sin n) 43758.5453)))

(defun light :float ()
	;its sector's light now, of the light it has and its darkest
	(defq l lit)
	(cond
		((kind-from fx +effect_size) (setq l lit))
		((kind-from fx +effect_glow) (setq l (mix dark lit (abs (- (* 2.0 (fract (/ time glow))) 1.0)))))
		((kind-from fx +effect_slow) (setq l (mix dark lit (clamp (* 1000.0 (- blink_lit (fract (/ time slow)))) 0.0 1.0))))
		((kind-from fx +effect_quick) (setq l (mix dark lit (clamp (* 1000.0 (- blink_lit (fract (/ time quick)))) 0.0 1.0))))
		((kind-from fx +effect_flicker) (setq l (mix lit dark (clamp (* 1000.0 (- flick_dark (hash (+ (floor (* time flick)) (* lit 7.31) (* dark 3.17))))) 0.0 1.0)))))
	l)

(defun main :vec4 (:vec2 frag)
	(defq box (floor (+ frame half)) tx (+ at (vec2 0.0 (* slide time))) level 0.0 above 0.0 below 0.0)
	;the picture of the turn it is now, down from the first
	(setq (:y box) (+ (:y box) (* (floor (mod (* time turns) frames)) (:w box))))
	(if (kind-from sky +vertex_kind_sky)
		;the sky: the way from the eye, round and up, a column across of
		;how far round, a row down of how high
		(progn
			(defq d (- place eye) flat (length (:xz d))
				row (- sky_horizon (* sky_lens (/ (:y d) (max flat inside)))))
			(setq above (clamp (/ (- 0.0 row) sky_fade) 0.0 1.0)
				below (clamp (/ (- row (- (:z box) 1.0)) sky_fade) 0.0 1.0)
				tx (vec2 (clamp row 0.0 (- (:z box) 1.0))
				(* sky_turn (atan2 (- (:z d)) (:x d))))))
		;a surface: the map of its light, and less for how near
		(setq level (clamp (floor (- (* step_maps (- (- steps 1.0) (floor (/ (* (light) 255.0) steps))))
				(/ near (max (length (- place eye)) 1.0)))) 0.0 darkest)))
	;light made full, the brightest map, or invulnerable, its own; a shadow
	;darker, and gone where its hash says, this tic
	(defq shadow (clamp (* 1000.0 (- fx shadow_fx)) 0.0 1.0)
		gone (* shadow (floor (+ (hash (+ (dot (floor frag) (vec2 hash_x hash_y)) (floor (* time tics)))) half))))
	(setq level (min darkest (+ (mix (mix level 0.0 amp) invul_map invul) (* shadow shadow_maps))))
	;the middle of the texel, never its edge, where a box of the atlas meets
	;the next and the one read might be the next's; a wall's or a flat's
	;repeated, a thing's, clip, held to its picture, so at its very edge it
	;is never the far edge's
	(defq p (+ (:xy box) (floor (min (mix (mod tx (:zw box)) (max tx (vec2 0.0 0.0)) (vec2 clip clip))
		(- (:zw box) inside))) (vec2 half half))
		pixel (texture atlas (/ p atlas_size)))
	(if (< (:g pixel) half)
		(vec4 0.0)
		(vec4 (mix (mix (:rgb (texture palette (vec2 (/ (+ (floor (+ (* (:b pixel) 255.0) half)) half) 256.0)
				(/ (+ level half) maps))))
			(:rgb (texture palette (vec2 (/ (+ sky_top half) 256.0) (/ half maps)))) above)
			(:rgb (texture palette (vec2 (/ (+ sky_bottom half) 256.0) (/ half maps)))) below) (- 1.0 gone))))
