;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; sets of things that stand themselves up again: what is built of loose
; pieces, ./tumble.inc, is asleep till it is knocked, comes down as it may,
; and a while after goes back up, each to where it was. The machine of
; marbles, ./works.inc, and the castle, ./castle.inc, are of these.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/scalar.inc")
(import "./tumble.inc")

;what a set of things that stand themselves up is at: up, on its way down, and
;on its way back
(enums +set 0
	(enum up down_at rising))
(enums +stood 0
	(enum things homes at since moved))

(defq
	;how long a set is up before it is started, how long down before it goes back,
	;how long one takes to, and how much later the last goes than the first
	+set_wait +double_4 +set_down +double_4 +set_rise (n2d 0.9) +set_after +double_2 +set_moved +double_2)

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
	;none yet, of the things of a world
	(def this :tumble tumble :sets (list))

	(defmethod :set_of (things)
		; (. stander :set_of things)
		;things that stand themselves up again, asleep till they are knocked
		(each (# (. (get :tumble this) :rest %0)) things)
		(push (get :sets this) (list things (map (# (list (cat (elem-get %0 +tumbled_at)) (slice (elem-get %0 +tumbled_spin) +whirl_turn_first +whirl_size))) things) +set_up +double_0 0)))

	(defmethod :stand (set dt)
		; (. stander :stand set dt)
		;a set on: found down once one of it is well out of its place, back up a
		;while after no more of it are, though those that lean may never lie quite still
		(defq tumble (get :tumble this))
		(enum-bind +stood set things homes at since moved)
		(elem-set set +stood_since (setq since (+ since dt)))
		(defq go (lambda (to) (elem-set set +stood_at to) (elem-set set +stood_since +double_0)))
		(unless (= at +set_rising)
			(defq out (length (filter (const identity) (map (# (> (vec-dist (elem-get %0 +tumbled_at) (first %1)) +set_moved)) things homes)))))
		(case at
			(+set_up
				(elem-set set +stood_moved 0)
				(if (> out 0) (go +set_down_at)))
			(+set_down_at
				(cond
					((> out moved) (elem-set set +stood_moved out) (elem-set set +stood_since +double_0))
					((> since +set_down)
						(each (# (. tumble :hold %0 :t)) things)
						(elem-set set +stood_homes (map (# (list (first %0) (second %0) (cat (elem-get %1 +tumbled_at)) (slice (elem-get %1 +tumbled_spin) +whirl_turn_first +whirl_size))) homes things))
						(go +set_rising))))
			(+set_rising
				(defq n (n2d (length things)))
				(each (lambda (thing (home turn from was))
						(defq k (ease-unit (/ (- since (* +set_after (/ (n2d (!)) n))) +set_rise)) up (* +double_8 (sin (* k +double_pi))))
						(stand-put (elem-get thing +tumbled_at) (nums-add (nums-add from (nums-scale (nums-sub home from) k)) (doubles +double_0 up +double_0)))
						(stand-turn (elem-get thing +tumbled_spin) (quat-slerp was turn k)))
					things homes)
				(when (> since (const (+ +set_rise +set_after)))
					(each (# (. tumble :hold %0 :nil) (. tumble :rest %0)) things)
					(go +set_up)))))

	(defmethod :stand_all (dt)
		; (. stander :stand_all dt)
		(each (# (. this :stand %0 dt)) (get :sets this)))

	(defmethod :step (dt)
		; (. stander :step dt) -> stander
		;all that moves itself on by dt, a double, before the physics is
		(if (> dt +double_0) (. this :stand_all dt))
		this))
