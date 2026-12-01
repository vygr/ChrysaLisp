;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land, a pixel shader. It goes with land_vertex.shader.
;
; Grass, in layers. Its green wanders from grass to meadow over tens of
; metres, the low; each square of the land's grid, 4 m, is a little off
; that, yellower or bluer, lighter or darker, soft at its edges, gone
; while it is still a pixel or two across, as seen slant it streaks;
; and near the eye it is dappled, soft clumps of it and finer ones in
; them, lighter and darker, the mid, as far as (Detail) in app.lisp
; says. Grass is colour alone, none of its layers turns its face: seen
; low against the sun, a face turned by a noise is dark along hard edges
; that line up into streaks. No layer finer than the clumps. Rock where it is steep, its edge ragged,
; grey to warm over tens of metres, in bands up its face that wander,
; and blocks of it near, lighter and darker and turning the face. The
; verge by the road a shorter, paler grass. The gravel of the traps,
; its edge ragged and of earth, light and dry to grey and packed over
; metres, in mounds that the sun picks out, rippled near the eye, and
; stones and grit in it, filtered along the way it is seen, as a
; picture's filtering would, so it is a fine grain seen slant, not a
; shimmer. Lit by the day,
; look.shader. Far off, past where the
; trees are drawn, the land is the dark green of the woods where they
; are thick.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun.shader")

;the way the light comes from, its colour, the sky above and the haze
(definput :vec3 sun daylight above haze)
;the headlights, where, which way, their right and up, and how much on
(definput :vec3 lamp lamp_way lamp_side lamp_up)
(definput :float lamps)
;how far the land's noise is moved, land.shader, for the woods far off
(definput :vec2 land_shift)
(definput :vec3 eye)
;how far the dapple reaches, (Detail) in app.lisp: 1 all the way, less
;nearer, 0 none
(definput :float dapple_reach 1.0)
;the sun's map, lib/gpu/sun.inc: is it on, how many pixels across, and
;how much nearer the sun a face may be found than it is
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)

(defvarying :vec3 place facing)
(defvarying :vec2 marks)
(defvarying :float fade)
(defvarying :vec3 sun_at)

(defconst grass (vec3 0.25 0.43 0.16))
(defconst meadow (vec3 0.42 0.50 0.20))
(defconst verge (vec3 0.36 0.52 0.24))
(defconst gravel (vec3 0.76 0.70 0.56))
(defconst gravel_grey (vec3 0.55 0.53 0.49))
(defconst earth (vec3 0.33 0.27 0.19))
;rock: grey to warm, how steep it begins and is whole, how ragged its
;edge; its bands, how many a metre up and how much lighter and darker;
;its blocks, how many a metre, how much they turn the face and how much
;lighter and darker, and how far their slope is measured
(defconst rock_grey (vec3 0.36 0.34 0.32))
(defconst rock_warm (vec3 0.52 0.45 0.36))
(defconst rock_from 0.82)
(defconst rock_whole 0.7)
(defconst rock_ragged 0.14)
(defconst strata 0.7)
(defconst strata_shade 0.2)
(defconst block 0.8)
(defconst block_tilt 0.35)
(defconst block_shade 0.22)
(defconst block_step 0.12)
;gravel: how big its patches of light and grey, how much of its edge is
;earth, its mounds, how many a metre, how much they turn the face and
;how much lighter and darker; how ragged its edge, how much lighter and
;darker its small patches,
(defconst gravel_size 0.08)
(defconst gravel_earth 0.6)
(defconst mound 0.25)
(defconst mound_tilt 0.4)
(defconst mound_shade 0.08)
;its ripples, how many a metre, how much they turn the face and how much
;lighter and darker, how far they reach, and its stones, how many a
;metre and how much lighter and darker
(defconst gravel_ragged 1.2)
(defconst gravel_patch 0.2)
(defconst ripple 1.6)
(defconst ripple_tilt 0.3)
(defconst ripple_shade 0.1)
(defconst ripple_near 10.0)
(defconst ripple_far 120.0)
(defconst stones 7.0)
(defconst stones_shade 0.3)
(defconst grit 18.0)
(defconst grit_shade 0.25)
;how far off the dapple is whole and how far it is gone, how many clumps
;a metre, and how much lighter and darker a clump is; how far on a
;noise's slope is measured, (tilted)
(defconst dapple_near 6.0)
(defconst dapple_far 80.0)
(defconst clump 0.5)
(defconst dapple_shade 0.3)
(defconst step 0.1)
;the finer clumps within them, how many times finer and how much of the
;two they are
(defconst clump_fine 2.3)
(defconst clump_fine_part 0.5)
;the squares of the land's grid: how wide, how much of one is its edge,
;blended with its neighbour's, how much lighter or darker one may be,
;and from a little yellower to a little bluer; how wide a pixel is seen
;square on at a metre
(defconst square 5.3)
;how far the place a square is looked up at is moved, and the size of
;the noise that moves it, a metre
(defconst square_warp 2.5)
(defconst square_warp_size 0.16)
(defconst square_soft 0.35)
(defconst square_light 0.18)
(defconst yellower (vec3 1.12 1.04 0.80))
(defconst bluer (vec3 0.90 0.98 1.12))
(defconst pixel 0.0012)
;the woods far off: their green, from how far to how far they come in
;as the trees go, and how thick the woods are from and how quickly, as
;chunk.inc places the trees
(defconst woods_green (vec3 0.12 0.24 0.08))
(defconst woods_near 1300.0)
(defconst woods_far 2300.0)
(defconst woods_from 0.42)
(defconst woods_gain 5.0)

;a noise of k a metre across the land at a place, how high, 0 to 1,
;and the face tilted by its slope across it, by
(defun tilted :vec4 (:vec2 p :vec3 n :float k by)
	(defq h (noise2 (* p k))
		gx (- (noise2 (* (+ p (vec2 step 0.0)) k)) h) gz (- (noise2 (* (+ p (vec2 0.0 step)) k)) h))
	(vec4 (normalize (- n (* (/ by step) (vec3 gx 0.0 gz)))) h))

;a noise of k a metre through space at a place, how high, 0 to 1, and
;the face turned by its slope across it, by
(defun turned :vec4 (:vec3 p n :float k by)
	(defq h (noise3 (* p k))
		gx (- (noise3 (* (+ p (vec3 block_step 0.0 0.0)) k)) h)
		gy (- (noise3 (* (+ p (vec3 0.0 block_step 0.0)) k)) h)
		gz (- (noise3 (* (+ p (vec3 0.0 0.0 block_step)) k)) h))
	(vec4 (normalize (- n (* (/ by block_step) (vec3 gx gy gz)))) h))

;how much of a layer of a size is kept where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun layer-keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;how much of a layer of a size is kept where a pixel is foot wide, seen
;slant: gone while it is still some pixels across, as squashed by a
;slant look it streaks, where grass seen low is even but for the broad
(defun slant-keep :float (:float size foot)
	(- 1.0 (ease (* 0.1 size) (* 0.3 size) foot)))

;the same for the clumps, the mid, kept till squashed further: it is
;the colour of them that is seen, their tilt is little
(defun slant-keep-mid :float (:float size foot)
	(- 1.0 (ease (* 0.25 size) (* 0.8 size) foot)))

;a noise of k a metre, as a pixel seen slant on level land has it: four
;of it across the ground it covers, span along the way it is seen, put
;together, as a picture's filtering would. Fine detail is then a grain
;across the way it is seen, not a shimmer
(defun along-noise :float (:vec2 p :float k :vec2 along :float span)
	(defq d (* along (* 0.25 span)) a (- p (* d 1.5)))
	(defq s (+ (noise2 (* a k)) (noise2 (* (+ a d) k))))
	(setq s (+ s (noise2 (* (+ a (* d 2.0)) k)) (noise2 (* (+ a (* d 3.0)) k))))
	(* 0.25 s))

;how much of such a layer of a size is kept: as a pixel across grows near
;as wide as it, and as the four can no longer hold the ground along
(defun along-keep :float (:float size across span)
	(* (- 1.0 (ease (* 0.4 size) (* 0.8 size) across)) (- 1.0 (ease (* 2.0 size) (* 4.0 size) span))))

;lighter or darker by much, of a noise from 0 to 1
(defun shaded :float (:float h much)
	(+ 1.0 (* much (- (* 2.0 h) 1.0))))

;the grass wandering, two sizes of noise, the second twice as fine and
;turned, from 0 to near 1
(defun wander :float (:vec2 p)
	(+ (* 0.65 (noise2 p))
		(* 0.35 (noise2 (vec2 (- (* (:x p) 1.6) (* (:y p) 1.2)) (+ (* (:x p) 1.2) (* (:y p) 1.6)))))))

;a square's own, of its place on the grid: its hue, 0 yellower to 1
;bluer, and how much lighter or darker, -0.5 to 0.5
(defun own :vec2 (:vec2 i)
	(defq h (lattice2 i))
	(vec2 h (- (fract (* h 7.31)) 0.5)))

;the own of the square a place is in, blended with its neighbour's
;across a band square_soft of a square wide at the edge between. The
;squares are turned off the land's grid and of another size, so none
;lies on a cell of the mesh, which would show it, and the place looked
;up is moved by a noise, so their edges wander and they are patches, not
;a chequer
(defun squares :vec2 (:vec2 p)
	(defq w (vec2 (- (noise2 (* p square_warp_size)) 0.5) (- (noise2 (+ (* p square_warp_size) (vec2 7.3 1.9))) 0.5))
		m (+ p (* w (* 2.0 square_warp))))
	(defq r (vec2 (- (* 0.8 (:x m)) (* 0.6 (:y m))) (+ (* 0.6 (:x m)) (* 0.8 (:y m))))
		q (- (/ r square) (vec2 0.5 0.5)) i (floor q) f (fract q)
		lo (- 0.5 (* 0.5 square_soft)) hi (+ 0.5 (* 0.5 square_soft)))
	(defq wx (ease lo hi (:x f)) wz (ease lo hi (:y f)))
	(mix (mix (own i) (own (+ i (vec2 1.0 0.0))) wx)
		(mix (own (+ i (vec2 0.0 1.0))) (own (+ i (vec2 1.0 1.0))) wx) wz))

(defun main :vec4 (:vec2 frag)
	(defq n0 (normalize facing) n n0 p (:xz place) dist (length (- place eye)))
	(defq g (clamp (+ (* 2.0 (- (:x marks) 0.25)) (* gravel_ragged (- (noise2 (* p 0.7)) 0.5))) 0.0 1.0))
	;the low, grass to meadow over tens of metres, pushed towards each
	;so it is seen
	(defq colour (mix grass meadow (ease 0.3 0.7 (wander (* p 0.012)))))
	;each square its own, gone as a pixel grows near as wide as a square
	(defq way (/ (- place eye) (max dist 0.001))
		foot (/ (* dist pixel) (max 0.05 (abs (dot way n))))
		;as seen on level land, of the eye's ray alone, not the mesh's
		;normal, which shows the mesh and changes as a chunk changes
		;level: what the grass's layers fade by
		flat (/ (* dist pixel) (max 0.05 (abs (:y way)))))
	(defq keep (slant-keep-mid square flat))
	(when (> keep 0.0)
		(defq o (squares p))
		(setq colour (* colour (mix (vec3 1.0 1.0 1.0) (mix yellower bluer (:x o)) keep)
			(+ 1.0 (* 2.0 square_light keep (:y o))))))
	;the mid, soft clumps and finer ones in them, near the eye
	(defq far_by (max dapple_reach 0.0001)
		near (* (- 1.0 g) (- 1.0 (ease (* dapple_near far_by) (* dapple_far far_by) dist))
			(slant-keep-mid (/ 1.0 clump) flat)))
	(if (<= dapple_reach 0.0) (setq near 0.0))
	(when (> near 0.0)
		(defq both (mix (noise2 (* p clump)) (noise2 (* p (* clump clump_fine))) clump_fine_part))
		(setq colour (* colour (shaded both (* near dapple_shade)))))
	;rock where it is steep, its edge ragged
	(defq ragged (* rock_ragged (- (noise2 (* p 0.3)) 0.5))
		steep (ease (+ rock_from ragged) (+ rock_whole ragged) (:y n0)))
	(when (> steep 0.0)
		;grey to warm over tens of metres, in bands up it that wander
		(defq rc (mix rock_grey rock_warm (wander (* p 0.02))) rn n0
			up (+ (:y place) (* 3.0 (noise2 (* p 0.08)))))
		(defq sk (layer-keep (/ 1.0 strata) foot))
		(if (> sk 0.0)
			(setq rc (* rc (shaded (noise2 (vec2 (* up strata) (* 0.05 (+ (:x p) (:y p))))) (* strata_shade sk)))))
		;blocks near, lighter and darker, turning the face
		(defq bk (layer-keep (/ 1.0 block) foot))
		(if (<= dapple_reach 0.0) (setq bk 0.0))
		(when (> bk 0.0)
			(defq t (turned place n0 block (* block_tilt bk)))
			(setq rn (:xyz t) rc (* rc (shaded (:w t) (* block_shade bk)))))
		(setq colour (mix colour rc steep) n (normalize (mix n rn steep))))
	(setq colour (mix colour verge (clamp (* 2.0 (- (:y marks) 0.25)) 0.0 1.0)))
	;gravel, in patches, rippled near the eye, and stones in it
	(when (> g 0.0)
		;light and dry to grey and packed, earth at its edge
		(defq gc (mix gravel gravel_grey (ease 0.3 0.7 (wander (* p gravel_size)))) gn n0)
		(setq gc (mix (* gc (shaded (noise2 (* p 0.45)) gravel_patch)) earth (* gravel_earth 4.0 g (- 1.0 g))))
		;mounds, as seen till squashed
		(defq mk (slant-keep-mid (/ 1.0 mound) flat))
		(when (> mk 0.0)
			(defq t (tilted p n0 mound (* mound_tilt mk)))
			(setq gn (:xyz t) gc (* gc (shaded (:w t) (* mound_shade mk)))))
		(defq rk (* (- 1.0 (ease (* ripple_near far_by) (* ripple_far far_by) dist)) (slant-keep (/ 1.0 ripple) flat)))
		(if (<= dapple_reach 0.0) (setq rk 0.0))
		(when (> rk 0.0)
			(defq t (tilted p gn ripple (* ripple_tilt rk)))
			(setq gn (:xyz t) gc (* gc (shaded (:w t) (* ripple_shade rk)))))
		;stones and grit in it, filtered along the way they are seen
		(defq along (normalize (+ (:xz way) (vec2 0.0001 0.0))) across (* dist pixel)
			stk (along-keep (/ 1.0 stones) across flat) grk (along-keep (/ 1.0 grit) across flat))
		(if (> stk 0.0) (setq gc (* gc (shaded (along-noise p stones along flat) (* stones_shade stk)))))
		(if (> grk 0.0) (setq gc (* gc (shaded (along-noise p grit along flat) (* grit_shade grk)))))
		(setq colour (mix colour gc g) n (normalize (mix n gn g))))
	(defq far (ease woods_near woods_far dist))
	(if (> far 0.0)
		(setq colour (mix colour woods_green
			(* far (clamp (* (- (woods p land_shift) woods_from) woods_gain) 0.0 1.0)))))
	(defq more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight)
	(defq seen (sun-reach sun_at n sun sun_on sun_texels sun_bias))
	(vec4 (lit-seen colour n sun light above haze fade more seen) 1.0))
