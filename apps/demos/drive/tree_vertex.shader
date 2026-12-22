;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees, a vertex shader, for tree_lit.shader.
;
; A kind's mesh, trees.inc, drawn as each tree of a chunk, its instances,
; (definstance): a vertex of the mesh where it is in the cube -1 to 1, its
; normal, 0 for the crown or 1 for the trunk, and its place and normal on
; the mesh a level coarser; a tree where its foot is and its size, its
; height, the cosine and sine of its turn, its tint, its kind and how wide
; it is of its height, so trees of a kind are not all one shape, and how
; far it leans, across of up, more the higher up it. Between how far off
; morph says, the tree is brought from its own shape to the coarser one,
; as the land under it is, land_vertex.shader, so it is the shape of the
; one that takes its place by where the two change places; then turned
; about its foot, sized and moved there. The pixel shader is handed where
; it is, its normal, its paint, the tree's tint, 2 more for the trunk and
; 4 more for each kind before its own, how much of the sky reaches it,
; less low in the crown, on a face that looks down and on the trunk, how
; far into the haze it is and where it is in the sun's view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")
(import "lib/gpu/shaders/sun_place.shader")

;how the world is seen, and the sun's view, lib/gpu/sun.inc; and where
;it is seen from
(definput :mat4 lens sun_lens)
(definput :vec3 eye)
;how far off, across the land, a tree begins to be brought to the level
;up, and is all of it
(definput :vec2 morph)
;how far out from a face, along its normal, the sun's map is looked up,
;a pixel and a half of it, so a face slanted along the light does not
;fall into its own place in the map, stripes of shade that ripple as the
;sun moves
(definput :float sun_push 0.0)

(defattr :vec3 position normal)
(defattr :vec2 part)
(defattr :vec3 coarse coarse_normal)
(definstance :vec4 at)
(definstance :vec2 turn)
(definstance :vec3 look)
(definstance :vec2 lean)

(defvarying :vec3 place facing sun_at)
(defvarying :float tint fade sky)

(defun main :vec4 ()
	(defq c (:x turn) s (:y turn) k (:w at) kw (* k (:z look)) foot (:xyz at)
		off (length (- (:xz foot) (:xz eye)))
		blend (clamp (/ (- off (:x morph)) (- (:y morph) (:x morph))) 0.0 1.0)
		p (mix position coarse blend) m (mix normal coarse_normal blend)
		high (* k (+ (:y p) 1.0))
		world (+ foot (vec3 (+ (* kw (- (* c (:x p)) (* s (:z p)))) (* high (:x lean))) high
			(+ (* kw (+ (* s (:x p)) (* c (:z p)))) (* high (:y lean)))))
		up (clamp (* 0.6 (+ (:y position) 0.8)) 0.0 1.0) down (max 0.0 (- 0.0 (:y normal))))
	;where the vertex is as the sun's map has it, tree_sun.shader, not
	;brought to the level up, or a crown would be in its own shade
	(defq high0 (* k (+ (:y position) 1.0))
		world0 (+ foot (vec3 (+ (* kw (- (* c (:x position)) (* s (:z position)))) (* high0 (:x lean))) high0
			(+ (* kw (+ (* s (:x position)) (* c (:z position)))) (* high0 (:y lean))))))
	(setq place world
		;a normal stretched as the inverse of how wide it is made
		facing (normalize (vec3 (/ (- (* c (:x m)) (* s (:z m))) (:z look)) (:y m) (/ (+ (* s (:x m)) (* c (:z m))) (:z look))))
		tint (+ (:x look) (* 2.0 (:x part)) (* 4.0 (:y look)))
		fade (ease haze_near haze_far (length (- world eye)))
		sun_at (:xyz (* sun_lens (sun-place world0 facing sun_push)))
		sky (- (+ 0.5 (* 0.5 up)) (* 0.15 down)))
	(if (> (:x part) 0.5) (setq sky 0.7))
	(* lens (vec4 world 1.0)))
