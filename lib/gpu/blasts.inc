;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Blasts, what comes of a thing being hit, burning and blowing up: sparks
; off metal, shards of its own paint, a ball of fire, fires left burning and
; their smoke, all of them together, of ./sparks.inc, ./fires.inc and
; ./particles.inc, for an app that shows such things. scale is how big its
; things are, 1 a machine of five metres, so a toy's blast is a toy's.
;
;	(defq blasts (Blasts scale +mesh_blast))
;	(. blasts :meshes render)
;	(. blasts :spark at seconds way)
;	(. blasts :shards tone at seconds 12)
;	(. blasts :blow tone at seconds 1.0)
;	(. blasts :burn at big life seconds key)
;	(. blasts :fume at big seconds dt 0.5)
;	(. blasts :step seconds dt where under)
;	(lights-vals (lights-near (. blasts :lights seconds eye) 8))
;	(cat draws (. blasts :draws seconds view_vals sun daylight above))
;
; Its draws are seen through, so after all that is not, the sky too.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/random.inc")
(import "./particles.inc")
(import "./sparks.inc")
(import "./bolts.inc")
(import "./lights.inc")
(import "./fires.inc")

;its meshes, from the first number it is given on
(enums +blast 0
	(enum shard streak puff fire))

;module
(env-push)

(defq +spark_files `'(,+particle_vertex "lib/gpu/shaders/spark_lit.shader")
	;what pulls the sparks down, how few pixels a streak is; how big a shard and
	;a streak of a hit are, of a blast's
	+spark_pull (doubles +double_0 -9.81d +double_0) +spark_pixels +double_2 +shard_small 0.7d +streak_small 0.3d
	;a ball of fire's specks, how far out they start, how fast and how big, how
	;long they last, their colour and how much they hide
	+ball_specks 90d +ball_out +double_4 +ball_fast 22d +ball_size 2.2d +ball_life 0.7d +ball_colour (doubles +double_1 0.55d 0.15d) +ball_hide 0.8d +ball_pull (doubles +double_0 +double_0 +double_0)
	;how bright one is to what is round it, and how long; and a fire, a metre of
	;its size, and how far off it is then none
	+ball_shines 4.5d +ball_flash 0.7d +fire_shines 1.8d +fire_shines_to 160d
	;how many shards and streaks a blast throws, and a hit
	+blow_shards 60d +blow_streaks 50d +hit_streaks 7
	;smoke: puffs a second off a fire, how long one lasts, what the air does to
	;it, its colour, how thick, and how far in from its edge it fades
	+smoke_rate 9d +smoke_life 2.6d +smoke_pull (doubles 0.25d -0.95d 0.15d) +smoke_grey (doubles 0.17d 0.16d 0.15d) +smoke_thick 0.55d +smoke_soft 0.45d
	;the most fires there may be
	+fires_most 24
	+grey_of (doubles 0.3d 0.59d 0.11d))

(defun puff-light (sun daylight above)
	; (puff-light sun daylight above) -> doubles
	;the day's light on smoke, the sun's where it is up and the sky's, the same
	;all over a frame, puff_lit.shader's light
	(defq grey (nums-dot above +grey_of) sky (nums-add (nums-scale above 0.4d) (nums-scale (const (doubles +double_1 +double_1 +double_1)) (* grey 0.6d))))
	(nums-add (nums-add (nums-scale daylight (* 1.2d (max (second sun) +double_0))) (nums-scale sky 1.4d)) (const (doubles 0.06d 0.06d 0.06d))))
;module

(defclass Blasts (scale mesh) :nil
	; (Blasts scale mesh) -> blasts
	;none yet, of things so big, its meshes numbered from mesh on
	(def this :scale scale :mesh mesh :flashes (list) :showers (pmap) :ball (Particles (list (+ mesh +blast_puff)) +ball_life)
		:smoke (Particles (list (+ mesh +blast_puff)) +smoke_life) :fires (Fires (+ mesh +blast_fire) +fires_most))

	(defmethod :meshes (render)
		; (. blasts :meshes render) -> blasts
		;its meshes given to a render
		(defq mesh (get :mesh this))
		(.-> render (:mesh (+ mesh +blast_shard) (particle-shard-mesh) (first +spark_files)) (:mesh (+ mesh +blast_streak) (particle-streak-mesh) (first +spark_files))
			(:mesh (+ mesh +blast_puff) (particle-puff-mesh) (first +puff_files)) (:mesh (+ mesh +blast_fire) (particle-speck-mesh) (first +fire_files)))
		this)

	(defmethod :shower (tone)
		; (. blasts :shower tone) -> particles
		;the sparks and shards of one paint, a draw of each its own
		(defq own (pfind (get :showers this) tone))
		(unless own
			(defq mesh (get :mesh this))
			(pinsert (get :showers this) tone (setq own (Particles (list (+ mesh +blast_shard) (+ mesh +blast_streak)) +sparks_life))))
		own)

	(defmethod :spark (at seconds way)
		; (. blasts :spark at seconds way) -> blasts
		;metal hit: a few streaks off it, the way given
		(sparks-throw (. this :shower +shard_tone) at seconds 0 +hit_streaks (get :scale this) way (* (get :scale this) +streak_small))
		this)

	(defmethod :shards (tone at seconds many)
		; (. blasts :shards tone at seconds many) -> blasts
		;so many shards of a paint thrown off it
		(sparks-throw (. this :shower tone) at seconds many 0 (get :scale this) :nil +shard_small)
		this)

	(defmethod :blow (tone at seconds big)
		; (. blasts :blow tone at seconds big) -> blasts
		;a thing blown up, so big: a ball of fire, its paint in shards, and streaks
		(defq size (* big (get :scale this)) pieces (list))
		(times (n2i (* +ball_specks (min +double_1 (max +double_1/3 big))))
			(defq way (rnd-way))
			(push pieces (particle-piece (nums-add at (nums-scale way (* +ball_out size (rnd-unit)))) (nums-scale way (* +ball_fast size (rnd-unit)))
				way +double_0 (* +ball_size size (+ +double_1/2 (rnd-unit))) seconds)))
		(. (get :ball this) :add 0 seconds pieces)
		(push (get :flashes this) (list at seconds big))
		(. this :shards tone at seconds (n2i (* +blow_shards big)))
		(sparks-throw (. this :shower +shard_tone) at seconds 0 (n2i (* +blow_streaks big)) (* size 1.3d) :nil (* size +streak_small))
		this)

	(defmethod :burn (at big life seconds key)
		; (. blasts :burn at big life seconds key) -> blasts
		;a fire so many metres high left on what its key says, (. fires :add)
		(. (get :fires this) :add at big life seconds key)
		this)

	(defmethod :burning? (key)
		; (. blasts :burning? key) -> :t | :nil
		;is there a fire on what a key says
		(if (some (# (eql (elem-get %0 +fire_key) key)) (get :all (get :fires this))) :t))

	(defmethod :fume (at big seconds dt much)
		; (. blasts :fume at big seconds dt much) -> blasts
		;the smoke a thing hurt gives off in dt, from a place, puffs so big, the
		;more the more it is hurt, 0 to 1
		(if (< (rnd-unit) (* dt much +smoke_rate))
			(. (get :smoke this) :add 0 seconds (list (particle-piece at (nums-scale (doubles (- (rnd-unit) +double_1/2) (+ +double_1 (rnd-unit)) (- (rnd-unit) +double_1/2)) 0.9d)
				(rnd-way) +double_0 (* big (+ +double_1/2 (rnd-unit))) seconds))))
		this)

	(defmethod :step (seconds dt where under)
		; (. blasts :step seconds dt where under) -> blasts
		;the fires on what they are on, (. fires :step), and their smoke
		(defq fires (get :fires this))
		(def this :flashes (filter (# (< (- seconds (second %0)) +ball_flash)) (get :flashes this)))
		(. fires :step seconds dt where under)
		(. (get :smoke this) :add 0 seconds (. fires :smoke seconds dt +smoke_rate))
		this)

	(defmethod :lights (seconds eye)
		; (. blasts :lights seconds eye) -> lights
		;what is blown up lights all round it, dying away, and so do the fires,
		;(light-of)
		(cat (map (lambda ((at born big)) (light-of eye at (* big +ball_shines (max +double_0 (- +double_1 (/ (- seconds born) +ball_flash)))) +ball_colour)) (get :flashes this))
			(. (get :fires this) :lights seconds eye +fire_shines +fire_shines_to)))

	(defmethod :clear ()
		; (. blasts :clear) -> blasts
		(each (# (. (second %0) :clear)) (partition (get :showers this) 2))
		(def this :flashes (list))
		(. (get :ball this) :clear)
		(. (get :smoke this) :clear)
		(. (get :fires this) :clear)
		this)

	(defmethod :draws (seconds lens eye right up pixel sun daylight above)
		; (. blasts :draws seconds lens eye right up pixel sun daylight above) -> draws
		;all there is of it, the smoke behind the fires, and the sparks before
		;both: how it is seen, how wide a pixel is a metre off, and the day's light
		(defq scale (get :scale this) spots (list (list 'lens lens) (list 'eye eye) (list 'right right) (list 'up up) (list 'pixel pixel) (list 'pixels +spark_pixels))
			puffs (list (list 'soft +smoke_soft) (list 'light (puff-light sun daylight above)) (list 'lit +double_1) (list 'most +smoke_thick) (list 'colour +smoke_grey)))
		(cat (. (get :smoke this) :draws seconds (cat spots (list (list 'gravity +smoke_pull))) puffs '() +puff_files :none)
			(. (get :fires this) :draws seconds lens eye +fire_files)
			(. (get :ball this) :draws seconds (cat spots (list (list 'gravity +ball_pull))) (list (list 'colour +ball_colour) (list 'most +ball_hide)) '() +puff_files :none)
			(reduce (lambda (out (tone shower))
					(cat out (. shower :draws seconds (cat spots (list (list 'gravity +spark_pull) (list 'long (* +spark_long scale))))
						(list (list 'sun sun) (list 'daylight daylight) (list 'above above) (list 'eye eye) (list 'tone tone) (list 'hot +spark_colour)) '() +spark_files)))
				(partition (get :showers this) 2) (list))))
)

;module
(export-symbols '(+spark_files ))
(export-classes '(Blasts))
(env-pop)
