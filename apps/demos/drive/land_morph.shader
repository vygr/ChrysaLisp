;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A vertex of a chunk of land brought to the level up and eased flat,
; for land_vertex.shader and land_sun.shader, so the land is drawn and
; casts its shade the one shape: between how far off from an eye morph
; says, from its own height and normal to those of the chunk a level up
; there, coarse, and past the trees from flat_from to flat_to eased flat
; at flat_y. No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how much of the way to the level up, and to flat, a vertex is, seen
;from eye
(defun morph-blend :float (:vec4 position :vec3 eye :vec2 morph)
	(defq off (length (- (:xz position) (:xz eye))))
	(min 1.0 (max 0.0 (/ (- off (:x morph)) (- (:y morph) (:x morph))))))

(defun morph-flat :float (:vec4 position :vec3 eye :float flat_from :float flat_to)
	(ease flat_from flat_to (length (- (:xz position) (:xz eye)))))

;where it is, and its normal, so brought
(defun morph-place :vec4 (:vec4 position :vec4 coarse :float blend :float level :float flat_y)
	(vec4 (:x position) (mix (mix (:y position) (:x coarse) blend) flat_y level) (:z position) 1.0))

(defun morph-facing :vec3 (:vec3 normal :vec4 coarse :float blend :float level)
	(normalize (mix (mix normal (:yzw coarse) blend) (vec3 0.0 1.0 0.0) level)))
