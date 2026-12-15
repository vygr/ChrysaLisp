;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, the sky a way, for a pixel shader to import: the sky shader
; sees it so, and a visitor and a buoy in their metal.
;
; The sky's map, (deftexture sky), of all of the sky, made once and kept,
; bake_space_sky.lisp: the nebula, the Pillars and the stars, all of it fixed
; on the sky. Where on the map a way is, sphere_uv.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sphere.shader")

(deftexture sky)

;a pixel of the sky's map as it is: each is kept as the root of half of
;it, space_sky_bake.shader, so a star on the galaxy's band, brighter than
;white, is not cut off at white, and the dark of the nebula has more
;steps of it
(defun sky-texel :vec3 (:vec2 uv)
	(defq c (:xyz (texture sky uv)))
	(* 2.0 c c))

;the sky a way, of a map of so many pixels, smooth: a texture is read the
;one pixel a place is in, so the four round it are read, each as it is,
;and mixed by how near it is to each, as a GPU's linear filter. Across it
;goes round, as the sky does, down it stops at the edge
(defun sky-in :vec3 (:vec3 d :vec2 pixels)
	(defq p (- (* (sphere_uv d) pixels) (vec2 0.5)) f (fract p) step (/ (vec2 1.0) pixels)
		a (* (+ (floor p) (vec2 0.5)) step)
		u0 (fract (:x a)) u1 (fract (+ (:x a) (:x step)))
		v0 (clamp (:y a) (* 0.5 (:y step)) (- 1.0 (* 0.5 (:y step))))
		v1 (clamp (+ (:y a) (:y step)) (* 0.5 (:y step)) (- 1.0 (* 0.5 (:y step)))))
	(mix (mix (sky-texel (vec2 u0 v0)) (sky-texel (vec2 u1 v0)) (:x f))
		(mix (sky-texel (vec2 u0 v1)) (sky-texel (vec2 u1 v1)) (:x f)) (:y f)))
