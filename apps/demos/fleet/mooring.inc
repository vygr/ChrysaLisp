;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a ship's mooring: held at its berth, nose on, till it is attacked;
; then it casts off and backs straight out, faster till it is as fast as it
; goes, and slows, its engines burning hard, to stand off clear of the
; station. From then on it is no part of the station.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/quaternion.inc")

;module
(env-push)

(defq ;how far out it stands off, metres, more than it is long, how fast it
	;gains speed and loses it, and the fastest it goes; how near there is
	;there; and how fast its engines come up to a full burn, a second
	+moor_far (n2d 320) +moor_push +double_2 +moor_fast (n2d 18) +moor_there (n2d 0.02) +moor_burn (n2d 0.7)
	;the way it backs out, aft, in its own frame
	+moor_aft (doubles +double_0 +double_0 +double_1))

(defclass Mooring () :nil
	; (Mooring) -> mooring
	;a ship at its berth
	(def this :gone +double_0 :speed +double_0 :burn +double_0 :state :docked)

	(defmethod :cast_off ()
		; (. mooring :cast_off) -> :t | :nil
		;the ship let go, if it was at its berth yet
		(when (eql (get :state this) :docked)
			(def this :state :leaving)
			:t))

	(defmethod :leaving? ()
		; (. mooring :leaving?) -> :t | :nil
		;is it on its way out
		(eql (get :state this) :leaving))

	(defmethod :step (dt)
		; (. mooring :step dt) -> double
		;it moved on: how much faster it goes aft than it did, less than 0
		;as it slows, and all it had as it comes to where it stands off
		(cond
			((. this :leaving?)
				(defq was (get :speed this) left (- +moor_far (get :gone this)) most (sqrt (* +moor_push +double_2 left))
					slowing (< most (+ was (* +moor_push dt)))
					speed (min (+ was (* +moor_push dt)) most +moor_fast) gone (+ (get :gone this) (* speed dt))
					burn (* +moor_burn dt))
				(if (< (- +moor_far gone) +moor_there)
					(setq gone +moor_far speed +double_0 burn (neg burn))
					(unless (and slowing (< most +moor_fast)) (setq burn (neg burn))))
				(def this :gone gone :speed speed :burn (max +double_0 (min +double_1 (+ (get :burn this) burn)))
					:state (if (= gone +moor_far) :away :leaving))
				(- speed was))
			(:t (def this :burn (max +double_0 (- (get :burn this) (* +moor_burn dt)))) +double_0)))

	(defmethod :place ((at turn))
		; (. mooring :place berth) -> (at turn)
		;where the ship of a berth, (at turn), is now
		(list (nums-add at (nums-scale (quat-vec3-rot turn +moor_aft) (get :gone this))) turn))
	)

;module
(export-symbols '(+moor_far +moor_fast +moor_aft))
(export-classes '(Mooring))
(env-pop)
