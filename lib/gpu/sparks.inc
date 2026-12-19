;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; sparks, the shower thrown off metal that is hit or blown up
;
; Shards of metal that tumble and hot streaks, pieces of a (Particles),
; particles.inc, whose first mesh is the shards' and second the streaks',
; so all that fly are two draws and the GPU moves them. A hit throws a
; few, a thing blown up many, bigger and faster.
;
; The pixel shader is lib/gpu/shaders/spark_lit.shader, the shards lit by
; a sun and a sky; an app that lights its metal its own way has its own,
; and the streaks' glow of lib/gpu/shaders/spark.shader.
;
;	(defq sparks (Particles (list +mesh_shard +mesh_streak) +sparks_life))
;	(. render :mesh +mesh_shard (particle-shard-mesh) +particle_vertex)
;	(. render :mesh +mesh_streak (particle-streak-mesh) +particle_vertex)
;	(sparks-throw sparks at seconds 2 4)
;	(cat draws (. sparks :draws seconds
;		(cat vvals (list (list 'long +spark_long))) pvals pictures files))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/random.inc")
(import "./particles.inc")

;module
(env-push)

;how long they last; a streak's length and width, its colour, and the
;shards' metal; how fast they fly at least and how much more, how fast a
;shard spins, how big at least and how much more
(defq +sparks_life (n2d 1.8) +spark_long +double_3 +spark_wide (n2d 0.18) +spark_colour (doubles +double_1 (n2d 0.62) (n2d 0.2))
	+shard_tone (doubles (n2d 0.85) (n2d 0.86) (n2d 0.88))
	+spark_least (n2d 12) +spark_more (n2d 45) +shard_spin (n2d 14) +shard_least (n2d 0.4) +shard_more (n2d 1.1))

(defun sparks-throw (sparks at seconds shards streaks &optional scale away small)
	; (sparks-throw sparks at seconds shards streaks [scale away small]) -> sparks
	;so many shards and streaks thrown out from a place, each its own way
	;and speed, a shard its own spin and size, so many times as fast and
	;big; off a face if away, the way off it, else every way; small, so
	;many times as big again and no slower, the streaks as wide
	(setd scale +double_1 small +double_1)
	(defq pieces (list) side (# (- (rnd-unit) +double_1/2)))
	(times (+ shards streaks)
		(defq way (vec-norm (doubles (side) (side) (side))) fast (* scale (+ +spark_least (* +spark_more (rnd-unit))))
			axis (vec-norm (doubles (side) (side) (side))) spin (* +shard_spin (rnd-unit)) size (* scale small (+ +shard_least (* +shard_more (rnd-unit)))))
		(and away (< (nums-dot way away) +double_0) (setq way (nums-scale way +double_-1)))
		(push pieces (particle-piece at (nums-scale way fast) axis spin (if (< (!) shards) size (* small +spark_wide)) seconds)))
	(. sparks :add 0 seconds (slice pieces 0 shards))
	(. sparks :add 1 seconds (slice pieces shards -1)))

;module
(export-symbols '(sparks-throw +sparks_life +spark_long +spark_colour +shard_tone))
(env-pop)
