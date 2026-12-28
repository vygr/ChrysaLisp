;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees, a pixel shader. It goes with tree_vertex.shader.
;
; Each kind its own green and its own bark, each tree's a little off its
; kind's, yellower or bluer, lighter or darker, of its tint. Over that, layers each finer than the
; one before: on a crown, clumps of leaves a metre or so across, lighter
; and darker and turning the face by their slope, and the leaves of them,
; a fine speckle; on a trunk, furrows up it, darker in them and turning
; the face across, and flakes of its bark. The clumps reach as far as the
; land's dapple does and the leaves and flakes as far as the road's grain,
; (Detail) in app.lisp, each gone as a pixel there grows as wide as it is,
; so none shimmers. Darker low in a crown and on a trunk, as the vertex
; says, less of the sky reaching it; lit by the day, look.shader, a crown
; a little from behind too, as leaves let the light through, a waxy sheen
; off it towards the sun, as much of the sun as reaches it, the sun's
; map, and the headlights.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/drive/kinds.inc")

(definput :vec3 sun daylight above haze eye lamp lamp_way lamp_side lamp_up)
(definput :float lamps)
;the sun's map, lib/gpu/sun.inc: is it on, how many pixels across, and
;how much nearer the sun a face may be found than it is
(definput :float sun_on 0.0)
(definput :float sun_texels 1024.0)
(definput :float sun_bias 0.0002)
;how far the clumps and the bark's furrows reach, and the leaves and
;the bark's flakes, (Detail) in app.lisp: 1 all the way, 0 none
(definput :float dapple_reach 1.0)
(definput :float grain_reach 1.0)

(defvarying :vec3 place facing sun_at)
(defvarying :float tint fade sky)

;how much light comes through a crown from behind
(defconst through 0.25)
;the clumps: how many a metre, how far their slope is measured, how much
;they turn the face and how much lighter and darker they are, and from
;how far they fade and are gone
(defconst clump 0.6 clump_step 0.15 clump_tilt 0.3 clump_shade 0.45)
;the finer clumps within them, how many times finer and how much of the
;two they are, and how far the two are stretched from their middle
(defconst clump_fine 2.3 clump_fine_part 0.35 clump_stretch 2.5 clump_near 15.0
	clump_far 200.0)
;each tree's own green, of its tint, a little off its kind's: from a
;little yellower to a little bluer, and a little lighter or darker
(defconst yellower (vec3 1.05 1.01 0.90) bluer (vec3 0.95 0.99 1.08)
	own_light 0.16)
;the leaves: how many a metre and how much lighter and darker; the bark's
;furrows, how many a metre round and up, how much darker in them and how
;much they turn the face, and its flakes, how many a metre and how much
;lighter and darker; how wide a pixel is seen square on at a metre
(defconst leaf 6.0 leaf_shade 0.28 furrow (vec3 7.0 0.6 7.0) furrow_shade 0.45
	furrow_tilt 0.03 flake 20.0 flake_shade 0.22 pixel 0.0012)
;a crown's sheen, how tight and how bright
(defconst sheen_tight 12.0 sheen 0.06)

;each kind's green, well apart: conifer dark and blue, broadleaf a mid
;green, poplar light and yellow, bush olive, pine a grey green, birch fresh
(defun crown-base :vec3 (:float kind)
	(if (kind-to kind +tree_conifer) (return (vec3 0.08 0.20 0.12)))
	(if (kind-to kind +tree_broadleaf) (return (vec3 0.20 0.35 0.09)))
	(if (kind-to kind +tree_poplar) (return (vec3 0.35 0.43 0.10)))
	(if (kind-to kind +tree_bush) (return (vec3 0.20 0.24 0.09)))
	(if (kind-to kind +tree_pine) (return (vec3 0.15 0.27 0.16)))
	(vec3 0.36 0.47 0.15))

;a tree turned early, of one more of chance of its tint: how many in all,
;and to what, a broadleaf copper and a birch gold, the rest never
(defconst turned_from 0.93 copper (vec3 0.27 0.13 0.07) gold (vec3 0.52 0.41 0.09))

(defun crown-turned :vec3 (:vec3 green :float kind by)
	(if (< by turned_from) (return green))
	(if (is-kind kind +tree_broadleaf) (return copper))
	(if (kind-from kind +tree_birch) (return gold))
	green)

;each kind's clumps, how many a metre, finer on a conifer, its sprays of
;needles, and on a poplar, small and smooth, and how much lighter and
;darker, more on a conifer, so dark that less is not seen
(defun clump-size :float (:float kind)
	(if (kind-to kind +tree_conifer) (return 1.25))
	(if (kind-to kind +tree_broadleaf) (return clump))
	(if (kind-to kind +tree_poplar) (return 0.9))
	0.8)

(defun clump-much :float (:float kind)
	(if (kind-to kind +tree_conifer) (return 0.75))
	(if (kind-to kind +tree_broadleaf) (return clump_shade))
	(if (kind-to kind +tree_poplar) (return 0.6))
	0.5)

;each kind's bark: conifer red brown, broadleaf grey brown, poplar pale,
;pine orange, birch near white
(defun bark :vec3 (:float kind)
	(if (kind-to kind +tree_conifer) (return (vec3 0.24 0.15 0.10)))
	(if (kind-to kind +tree_broadleaf) (return (vec3 0.28 0.22 0.17)))
	(if (kind-to kind +tree_bush) (return (vec3 0.52 0.50 0.45)))
	(if (kind-to kind +tree_pine) (return (vec3 0.44 0.25 0.14)))
	(vec3 0.78 0.77 0.73))

;how far a tree's own green may be off its kind's, of the most: a bush
;the most, from yellow green through olive to a dark blue green
(defun own-spread :float (:float kind)
	(if (is-kind kind +tree_bush) (return 3.0))
	1.0)

;how much of a layer of a size is kept where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun layer-keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;how much lighter or darker a layer of a noise of scale k makes a colour,
;by much, 1 none
(defun layer :float (:vec3 p k :float much)
	(+ 1.0 (* 2.0 much (- (noise3 (* p k)) 0.5))))

;the face turned by the slope of a noise of scale k across it, by
(defun turned :vec3 (:vec3 p n k :float by)
	(defq h (noise3 (* p k))
		gx (- (noise3 (* (+ p (vec3 clump_step 0.0 0.0)) k)) h)
		gy (- (noise3 (* (+ p (vec3 0.0 clump_step 0.0)) k)) h)
		gz (- (noise3 (* (+ p (vec3 0.0 0.0 clump_step)) k)) h)
		k2 (/ by clump_step))
	(normalize (- n (* k2 (vec3 gx gy gz)))))

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) kind (floor (/ tint 4.0)) rest (- tint (* 4.0 kind)) trunk 0.0)
	(if (>= rest 2.0) (setq trunk 1.0 rest (- rest 2.0)))
	(defq dist (length (- place eye)) way (/ (- place eye) (max dist 0.001))
		foot (/ (* dist pixel) (max 0.15 (abs (dot way n))))
		near (- 1.0 (ease (* clump_near dapple_reach) (* clump_far dapple_reach) dist))
		colour (bark kind))
	(if (<= dapple_reach 0.0) (setq near 0.0))
	(cond
		((> trunk 0.5)
			;furrows up it, near the eye, and flakes of its bark
			(when (> near 0.0)
				(defq f (noise3 (* place furrow)))
				(setq colour (* colour (- 1.0 (* furrow_shade near (- 1.0 f))))
					n (turned place n furrow (* furrow_tilt near))))
			(when (> grain_reach 0.0)
				(defq s (layer-keep (/ 1.0 flake) (/ foot grain_reach)))
				(if (> s 0.0) (setq colour (* colour (layer place (vec3 flake flake flake) (* flake_shade s)))))))
		(:t (setq colour (crown-turned (crown-base kind) kind (fract (* rest 23.7))))
			;its own green, a little off its kind's, of its tint and one more
			;of chance of it
			(defq hue rest light_by (- (fract (* rest 7.31)) 0.5) spread (own-spread kind)
				shift (+ (vec3 1.0 1.0 1.0) (* spread (- (mix yellower bluer hue) (vec3 1.0 1.0 1.0)))))
			(setq colour (* colour shift (+ 1.0 (* own_light (min spread 2.0) light_by))))
			;clumps of leaves, near the eye, and finer ones in them, lighter and
			;darker, stretched so they reach both
			(when (> near 0.0)
				(defq k (clump-size kind)
					both (mix (noise3 (* place k)) (noise3 (* place (* k clump_fine))) clump_fine_part)
					c (clamp (* clump_stretch (- both 0.5)) -1.0 1.0))
				(setq colour (* colour (+ 1.0 (* (clump-much kind) near c)))
					n (turned place n (vec3 k k k) (* clump_tilt near))))
			;the leaves, a fine speckle
			(when (> grain_reach 0.0)
				(defq s (layer-keep (/ 1.0 leaf) (/ foot grain_reach)))
				(if (> s 0.0) (setq colour (* colour (layer place (vec3 leaf leaf leaf) (* leaf_shade s))))))))
	;less of the sky low in a crown and on a trunk
	(setq colour (* colour sky))
	(defq seen (sun-reach sun_at n sun sun_on sun_texels sun_bias)
		more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight shine 0.0)
	;a crown lets some of the light through, so its side away from it is
	;not black, and is a little waxy, a sheen off it
	(when (< trunk 0.5)
		(setq more (+ more (* light (* through seen (max (- 0.0 (dot n sun)) 0.0)))))
		(defq off (reflect way n) glint (pow (max (dot off sun) 0.0) sheen_tight))
		(setq shine (* sheen seen glint (- 1.0 fade))))
	(defq lit_colour (lit-seen colour n sun light above haze fade more seen))
	(vec4 (+ lit_colour (* light shine)) 1.0))
