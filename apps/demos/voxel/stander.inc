;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; sets of things that stand themselves up again: what is built of loose
; pieces, ./tumble.inc, is asleep till it is knocked, comes down as it may,
; and once all of them have been still a while goes back up, each to where
; it was, together, as what fell of one may lie where another stands. The machine of
; marbles, ./works.inc, and the castle, ./castle.inc, are of these.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/scalar.inc")
(import "./tumble.inc")

;what a set of things that stand themselves up is at: up, on its way down, and
;on its way back
(enums +set 0
	(enum up down_at rising))
;a set: what it is of, where each belongs, and what it is at, since when and how
;many are out; and of a pane of glass, that is its pieces while it is not up,
;a +glazed, else :nil
(enums +stood 0
	(enum things homes at since moved pane))
;its mass, its shape, where it is, how it is turned, and the number its pieces are known by
(enums +glazed 0
	(enum mass which at turn id))

(defq
	;how long a set is up before it is started, how long down before it goes back, as built,
	;how long one takes to, and how much later the last goes than the first
	+set_wait 4d +set_down 15d +set_rise 0.9d +set_after 2d +set_moved 2d)

(defun stand-put (to from)
	; (stand-put to from)
	;the numbers of a doubles that is held made those of another, from its first on
	(each (# (elem-set to (!) %0)) from))

(defun stand-turn (spin turn)
	; (stand-turn spin turn)
	;the same of how one is turned
	(each (# (elem-set spin (+ (!) +whirl_turn_first) %0)) turn))

(defclass Stander (tumble) :nil
	; (Stander tumble) -> stander
	;none yet, of the things of a world, that go back so long after they are down,
	;all that are down as one, or each for itself if they are not near each other
	(def this :tumble tumble :sets (list) :down_for +set_down :together :t)

	(defmethod :set_of (things)
		; (. stander :set_of things)
		;things that stand themselves up again, asleep till they are knocked
		(each (# (. (get :tumble this) :rest %0)) things)
		(push (get :sets this) (list things (map (# (list (cat (elem-get %0 +tumbled_at)) (slice (elem-get %0 +tumbled_spin) +whirl_turn_first +whirl_size))) things) +set_up 0d 0 :nil)))

	(defmethod :pane_of (d which at turn)
		; (. stander :pane_of d which at turn)
		;a pane of glass at a place, whole again a while after it is broken
		(defq id (length (get :sets this)) pane (list d which at turn id))
		(push (get :sets this) (list (list (. this :pane pane)) '() +set_up 0d 0 pane)))

	(defmethod :pane (pane)
		; (. stander :pane pane) -> thing
		(enum-bind +glazed pane mass which at turn id)
		(. (get :tumble this) :pane mass which (cat at) turn id))

	(defmethod :stand (set dt)
		; (. stander :stand set dt)
		;a set on: found down once one of it is well out of its place, back up a
		;while after no more are, though those that lean may never lie quite still.
		;What is on its way back is met by nothing till it is there. If something is
		;where one is to be, that one is not let go of, and the set is down again
		(defq tumble (get :tumble this))
		(enum-bind +stood set things homes at since moved pane)
		(elem-set set +stood_since (setq since (+ since dt)))
		(defq go (lambda (to) (elem-set set +stood_at to) (elem-set set +stood_since 0d)))
		(unless (= at +set_rising)
			(defq out (if pane (if (= (elem-get (first things) +tumbled_quiet) +tumble_broken) 1 0) (length (filter (const identity) (map (# (> (vec-dist (elem-get %0 +tumbled_at) (first %1)) +set_moved)) things homes))))))
		(case at
			(+set_up
				(elem-set set +stood_moved 0)
				(if (> out 0) (go +set_down_at)))
			(+set_down_at
				(cond
					((> out moved) (elem-set set +stood_moved out) (elem-set set +stood_since 0d))
					((not (. this :still? set)))
					(pane
						(enum-bind +glazed pane at turn id)
						(defq pieces (. tumble :gather id))
						(elem-set set +stood_things (map (const first) pieces))
						(elem-set set +stood_homes (map (lambda ((thing middle))
							(list (nums-add at (quat-vec3-rot turn middle)) turn (cat (elem-get thing +tumbled_at)) (slice (elem-get thing +tumbled_spin) +whirl_turn_first +whirl_size))) pieces))
						(go +set_rising))
					(:t
						(each (# (. tumble :hold %0 :t)) things)
						(elem-set set +stood_homes (map (# (list (first %0) (second %0) (cat (elem-get %1 +tumbled_at)) (slice (elem-get %1 +tumbled_spin) +whirl_turn_first +whirl_size))) homes things))
						(go +set_rising))))
			(+set_rising
				(defq n (n2d (length things)))
				(each (lambda (thing (home turn from was))
						(when (or pane (= (elem-get thing +tumbled_quiet) +tumble_held))
							(defq k (ease-unit (/ (- since (* +set_after (/ (n2d (!)) n))) +set_rise)) up (* 8d (sin (* k +double_pi))))
							(stand-put (elem-get thing +tumbled_at) (nums-add (nums-add from (nums-scale (nums-sub home from) k)) (doubles 0d up 0d)))
							(stand-turn (elem-get thing +tumbled_spin) (quat-slerp was turn k))
							(when (and (not pane) (>= k 1d) (. tumble :clear? thing))
								(. tumble :hold thing :nil)
								(. tumble :rest thing))))
					things homes)
				(when (> since (const (+ +set_rise +set_after)))
					(cond
						((not pane)
							(elem-set set +stood_moved 0)
							(go (if (some (# (= (elem-get %0 +tumbled_quiet) +tumble_held)) things) +set_down_at +set_up)))
						((every (# (. tumble :clear? %0)) things)
							(. tumble :drop things)
							(elem-set set +stood_things (list (. this :pane pane)))
							(elem-set set +stood_homes '())
							(go +set_up)))))))

	(defmethod :still? (set)
		; (. stander :still? set) -> :t | :nil
		;has no more fallen for long enough, of all that is down or of this one
		(defq down_for (get :down_for this))
		(notany (# (and (= (elem-get %0 +stood_at) +set_down_at) (<= (elem-get %0 +stood_since) down_for)))
			(if (get :together this) (get :sets this) (list set))))

	(defmethod :stand_all (dt)
		; (. stander :stand_all dt)
		(each (# (. this :stand %0 dt)) (get :sets this)))

	(defmethod :step (dt)
		; (. stander :step dt) -> stander
		;all that moves itself on by dt, a double, before the physics is
		(if (> dt 0d) (. this :stand_all dt))
		this))
