;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the debris of blasts, a pixel shader. It goes with
; lib/gpu/shaders/particle_vertex.shader, the shards and the sparks of
; lib/gpu/sparks.inc.
;
; A shard is metal of its tone, lit as all the trench's metal is,
; ./trench.shader, the sky and the sun's glint seen in it, so it glints
; as it turns. A spark glows of itself, lib/gpu/shaders/spark.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/space_sky_map.shader")
(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/spark.shader")
(import "lib/gpu/shaders/kind.shader")
(import "lib/gpu/kinds.inc")
(import "./trench.shader")

;the way to the sun here, in the world, its light, the nebula's way and
;light, the eye, a shard's tone and a spark's colour; the sky's map's size
;and its turn, and the time
(definput :vec3 sun sun_light pillars_at pillars_light eye tone hot)
(definput :vec2 sky_pixels)
(definput :vec3 sky_x sky_y sky_z)
(definput :float seconds)

;what ./trench.shader is given: the ring's radius, the half width of the
;trench and of the ring's band; which beacons are out
(definput :float ring_radius half_wide band)
(definput :vec3 beacons_off)
;a shard's corners rounded, 0 a triangle to 0.5 a disc, and how soft its
;edge, (shard-cover)
(definput :float rounded 0.3 0.0 0.5)
(definput :float soft 0.0 0.0 0.5)

(defvarying :vec3 place facing local)
(defvarying :float fade form)

(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) to_eye (normalize (- eye place)))
	(if (kind-from form +particle_streak)
		(vec4 (spark-glow hot n to_eye fade) 1.0)
		(progn
			(defq face (max (dot n to_eye) 0.0)
				lit (mouth place sun ring_radius half_wide)
				bounce (reflect (- to_eye) n)
				sky_way (+ (* sky_x (:x bounce)) (* sky_y (:y bounce)) (* sky_z (:z bounce)))
				seen (+ (* (sky-in sky_way sky_pixels) (leaves place bounce ring_radius half_wide band))
					(* sun_light (* lit 6.0 (pow (max (dot bounce sun) 0.0) 120.0))))
				light (metal_light place n sun sun_light pillars_at pillars_light seconds ring_radius half_wide beacons_off))
			(vec4 (min (+ (* tone light) (* seen (+ 0.05 (* 0.25 (pow (- 1.0 face) 4.0))))) (vec3 1.0))
				(shard-cover (:xy local) rounded soft)))))
