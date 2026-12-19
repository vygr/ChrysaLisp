;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; fires, flames left burning by what was hit, for any demo that has them
;
; A fire is an instance of one square, stood upright and turned to the
; eye by the GPU, its flames noise, lib/gpu/shaders/fire_vertex.shader,
; or fire_reversed_vertex.shader in a frame whose depth is reversed, and
; fire_lit.shader: all of them one draw, moved by the time alone. It
; catches, burns and dies down over its life.
;
; It burns on something of the app's, its key, or on the ground, the key
; :ground, and never in the air: each step the app is asked where what it
; is on is now and if that is at rest, and when it is gone the fire falls,
; till the app finds it something else to burn on. It catches as that
; comes to rest, and is out as long as it moves or falls, a spark then,
; its embers left behind it, (:embers), for a Particles of the app's: one
; thrown, given a velocity and no key, is a spark that sets a fire going
; where it lands. Each is a light, (:lights), flickering,
; for lib/gpu/lights.inc. They are seen through, so drawn after the sky.
;
;	(defq fires (Fires +mesh_fire 48))
;	(. render :mesh +mesh_fire (particle-speck-mesh) (first +fire_files))
;	(. fires :add at size life seconds key [vel])
;	(. fires :step seconds dt (# (where it is, if at rest)) (# (what is under %0)))
;	(. embers :add 0 seconds (. fires :embers))
;	(. smoke :add 0 seconds (. fires :smoke seconds dt rate))
;	(cat draws (. fires :draws seconds lens eye +fire_files))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/random.inc")
(import "./particles.inc")
(import "./lights.inc")

;module
(env-push)

;the shaders, a fire's colour as a light, how long it takes to catch, to
;go out as what it is on moves, and how much of its life it dies down over, how fast one with nothing under
;it falls the faster, and how high in it its light is
(defq +fire_files ''("lib/gpu/shaders/fire_vertex.shader" "lib/gpu/shaders/fire_lit.shader")
	+fire_reversed_files ''("lib/gpu/shaders/fire_reversed_vertex.shader" "lib/gpu/shaders/fire_lit.shader")
	+fire_colour (doubles +double_1 (n2d 0.45) (n2d 0.12)) +fire_catch +double_1 +fire_out +double_1/4 +fire_dying (n2d 0.4)
	+fire_fall (n2d -9.81) +fire_lit_at (n2d 0.6)
	;an ember of a spark's, how big, how far apart they are left, how many
	;a step at most, how fast it must go to leave any and how fast they
	;drift
	+ember_size (n2d 0.16) +ember_apart (n2d 0.35) +ember_most 10 +ember_least +double_2 +ember_drift (n2d 0.7)
	;how high in a fire its smoke begins, of its size, and how fast it goes up
	+smoke_from (n2d 0.9) +smoke_rise (n2d 3.2))

(defun fire-heat (lit born life seconds)
	; (fire-heat lit born life seconds) -> double
	;how hot a fire is, 0 to 1: as much as it has caught, dying down at the
	;end of its life
	(* lit (max +double_0 (min +double_1 (/ (- life (- seconds born)) (* life +fire_dying))))))

(defun fire-embers (out from to seconds dt)
	; (fire-embers out from to seconds dt) -> out
	;the embers left by a spark gone from a place to another in a step, put
	;in out, none if it barely moved
	(defq far (vec-dist to from))
	(when (> far (* dt +ember_least))
		(defq n (max 1 (min +ember_most (n2i (/ far +ember_apart)))))
		(times n
			(defq back (/ (n2d (!)) (n2d n)))
			(push out (particle-piece (nums-add to (nums-scale (nums-sub from to) back)) (nums-scale (rnd-way) (* +ember_drift (rnd-unit)))
				(const (doubles +double_0 +double_0 +double_1)) +double_0 (* +ember_size (+ +double_1/2 (rnd-unit))) (- seconds (* dt back))))))
	out)

(defclass Fires (mesh most) :nil
	; (Fires mesh most) -> fires
	;the fires burning, no more than most, each (at size born life own key
	;vel lit): where its foot is, how big, when it was lit and how long it
	;burns, a number of its own, what it is on, :nil as it falls, how fast,
	;and how much it has caught, 0 to 1
	(def this :mesh mesh :most most :all (list) :embers (list))

	(defmethod :add (at size life seconds key &optional vel)
		; (. fires :add at size life seconds key [vel]) -> fires
		;one lit, on what its key says, or :nil to fall, thrown at vel if
		;given, till it is on something; the first lit let go of if there are too many
		(defq all (get :all this))
		(push all (list at size seconds life (rnd-unit) key (ifn vel (doubles +double_0 +double_0 +double_0)) +double_0))
		(if (> (length all) (get :most this)) (def this :all (slice all 1 -1)))
		this)

	(defmethod :step (seconds dt where under)
		; (. fires :step seconds dt where under) -> fires
		;each moved to where what it is on is, (where key) -> (at rests) |
		;:nil, catching if that rests, else going out; one whose is gone falls, till there is something under it to burn on,
		;(under at) -> (at key) | :nil; the burnt out let go of
		(defq embers (list))
		(def this :embers embers :all (filter (lambda (fire)
				(bind '(at & born life & key vel lit) fire)
				(defq more (min +double_1 (+ lit (/ dt +fire_catch))) less (max +double_0 (- lit (/ dt +fire_out))))
				(cond
					((>= (- seconds born) life) :nil)
					((eql key :ground) (elem-set fire 7 more))
					((and key (defq now_at (where key)))
						(elem-set fire 0 (first now_at))
						(elem-set fire 7 (if (second now_at) more less))
						(unless (second now_at) (fire-embers embers at (first now_at) seconds dt))
						:t)
					(:t (elem-set fire 5 :nil)
						(setq vel (nums-add vel (doubles +double_0 (* +fire_fall dt) +double_0)))
						(defq now_at (nums-add at (nums-scale vel dt)))
						(fire-embers embers at now_at seconds dt)
						(elem-set fire 0 now_at) (elem-set fire 6 vel) (elem-set fire 7 less)
						(when (defq on (under now_at))
							(elem-set fire 0 (first on)) (elem-set fire 5 (second on)) (elem-set fire 6 (doubles +double_0 +double_0 +double_0)))
						:t)))
			(get :all this)))
		this)

	(defmethod :smoke (seconds dt rate)
		; (. fires :smoke seconds dt rate) -> pieces
		;what smoke those burning gave off in the last dt, each rate puffs a
		;second, fewer as it dies down, going up from its top, bigger the
		;bigger it is, (particle-piece)s for a Particles of the app's, its
		;gravity the wind's
		(reduce (lambda (out (at size born life & & & lit))
				(when (< (rnd-unit) (* dt rate (fire-heat lit born life seconds)))
					(push out (particle-piece
						(nums-add at (doubles (* size (rnd-between +double_-1/4 +double_1/4)) (* size +smoke_from) (* size (rnd-between +double_-1/4 +double_1/4))))
						(doubles (rnd-between +double_-1/2 +double_1/2) (* +smoke_rise (rnd-between (const (n2d 0.7)) (const (n2d 1.3)))) (rnd-between +double_-1/2 +double_1/2))
						(rnd-way) +double_0 (* size (rnd-between (const (n2d 0.4)) (const (n2d 0.75)))) seconds)))
				out)
			(get :all this) (list)))

	(defmethod :embers ()
		; (. fires :embers) -> pieces
		;what the last step's sparks left behind them, (particle-piece)s
		(get :embers this))

	(defmethod :douse (at r &optional spared)
		; (. fires :douse at r [spared]) -> fires
		;those within r of a place put out for good, stamped on, but those
		;whose key is spared, (spared key), on what walks about
		(def this :all (filter (lambda ((from & & & & key &ignore)) (or (> (vec-dist from at) r) (and spared (spared key)))) (get :all this)))
		this)

	(defmethod :clear ()
		; (. fires :clear) -> fires
		(def this :all (list) :embers (list))
		this)

	(defmethod :count ()
		; (. fires :count) -> num
		(length (get :all this)))

	(defmethod :draws (seconds lens eye files)
		; (. fires :draws seconds lens eye files) -> draws
		;all of them that have caught a draw, if there are any
		(if (empty? (defq all (filter (# (> (elem-get %0 7) +double_0)) (get :all this)))) (list)
			(list (list (list (get :mesh this) (nums-convert (apply (const cat) (map (lambda ((at size born life own & & lit))
						(cat at (doubles size (fire-heat lit born life seconds) own))) all)) (floats)))
				(list (list 'lens lens) (list 'eye eye)) (list (list 'seconds seconds)) '() files))))

	(defmethod :lights (seconds eye bright far)
		; (. fires :lights seconds eye bright far) -> lights
		;the light of each, (light-of), so bright a metre of its size,
		;flickering, the less the further off, none at far, so one coming to
		;be among the nearest does not jump
		(map (lambda ((at size born life own & & lit))
				(defq w (* own (const (n2d 100))) off (- +double_1 (/ (vec-dist at eye) far)))
				(light-of eye (nums-add at (doubles +double_0 (* size +fire_lit_at) +double_0))
					(* bright size (fire-heat lit born life seconds) (max +double_0 off)
						(+ (const (n2d 0.8)) (* (const (n2d 0.13)) (sin (+ w (* seconds (const (n2d 11)))))) (* +double_1/10 (sin (+ w w (* seconds (const (n2d 23))))))))
					+fire_colour))
			(filter (# (> (elem-get %0 7) +double_0)) (get :all this))))
	)

;module
(export-symbols '(fire-heat))
(export-symbols '(+fire_files +fire_reversed_files +fire_colour))
(export-classes '(Fires))
(env-pop)
