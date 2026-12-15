;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, the sky's map, a pixel shader, drawn once by bake_space_sky.lisp with
; the library's sky_vertex.shader over all of a picture of the map's
; size: each pixel a way, by where it is on it, as sphere_uv has it.
;
; The nebula of all of the sky, bake_space_nebula.lisp, and the stars,
; space_stars.inc, the map being of the stars' size and their pixels its
; own, so a star is as sharp as it was. Where the Pillars are their
; picture is laid over the nebula, as much as they are seen there, their
; edge uneven, space_pillars.shader, and the stars few in them, as their
; picture has its own. Each pixel is kept as the root of half of what it
; is, space_sky_map.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./space_pillars.shader")

(deftexture nebula)
(deftexture stars)
(deftexture pillars)

;where the Pillars are, and the sizes of the three pictures, pixels
(definput :vec3 pillars_at pillars_across pillars_up)
(definput :vec2 pillars_size nebula_pixels stars_pixels pillars_pixels)

(defvarying :vec2 screen)

;a picture at a place on it, smooth, as the sky's map is read: down it
;stops at the edge, across too for the Pillars, but the nebula and the
;stars go round, as the sky does
(defun smooth :vec3 (:int which :vec2 uv pixels)
	(defq p (- (* uv pixels) (vec2 0.5)) f (fract p) step (/ (vec2 1.0) pixels)
		a (* (+ (floor p) (vec2 0.5)) step)
		u0 (fract (:x a)) u1 (fract (+ (:x a) (:x step)))
		v0 (clamp (:y a) (* 0.5 (:y step)) (- 1.0 (* 0.5 (:y step))))
		v1 (clamp (+ (:y a) (:y step)) (* 0.5 (:y step)) (- 1.0 (* 0.5 (:y step))))
		c00 (vec3 0.0) c10 (vec3 0.0) c01 (vec3 0.0) c11 (vec3 0.0))
	(when (= which 0)
		(setq u0 (clamp (:x a) (* 0.5 (:x step)) (- 1.0 (* 0.5 (:x step))))
			u1 (clamp (+ (:x a) (:x step)) (* 0.5 (:x step)) (- 1.0 (* 0.5 (:x step))))))
	(cond
		((= which 0)
			(setq c00 (:xyz (texture pillars (vec2 u0 v0))) c10 (:xyz (texture pillars (vec2 u1 v0)))
				c01 (:xyz (texture pillars (vec2 u0 v1))) c11 (:xyz (texture pillars (vec2 u1 v1)))))
		((= which 1)
			(setq c00 (:xyz (texture nebula (vec2 u0 v0))) c10 (:xyz (texture nebula (vec2 u1 v0)))
				c01 (:xyz (texture nebula (vec2 u0 v1))) c11 (:xyz (texture nebula (vec2 u1 v1)))))
		(:t (setq c00 (:xyz (texture stars (vec2 u0 v0))) c10 (:xyz (texture stars (vec2 u1 v0)))
				c01 (:xyz (texture stars (vec2 u0 v1))) c11 (:xyz (texture stars (vec2 u1 v1))))))
	(mix (mix c00 c10 (:x f)) (mix c01 c11 (:x f)) (:y f)))

(defun main :vec4 (:vec2 frag)
	;the pixel's place on the map, and its way, the round and the height
	(defq at (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		lon (* "3.1415927" (:x screen)) lat (* "1.5707963" (:y screen)) cl (cos lat)
		d (vec3 (* cl (sin lon)) (sin lat) (- 0.0 (* cl (cos lon))))
		seen 0.0 picture (vec3 0.0))
	(when (> (dot d pillars_at) 0.5)
		(defq xy (pillars-xy d pillars_at pillars_across pillars_up pillars_size))
		(setq seen (pillars-seen d xy))
		(if (> seen 0.0)
			(setq picture (smooth 0 (vec2 (+ 0.5 (* 0.5 (:x xy))) (- 0.5 (* 0.5 (:y xy)))) pillars_pixels))))
	;kept as the root of half of it, space_sky_map.shader: a star on the band
	;goes over white, and the dark of the nebula has more steps
	(defq c (* 0.5 (+ (mix (smooth 1 at nebula_pixels) picture seen) (* (smooth 2 at stars_pixels) (- 1.0 (* 0.85 seen))))))
	(vec4 (sqrt (:x c)) (sqrt (:y c)) (sqrt (:z c)) 1.0))
