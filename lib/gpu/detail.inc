;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; detail, how much an app draws fitted to what the machine keeps up with
;
; A ladder of rungs, 0 all of it and each rung after less, the app's own
; to say what each is. Once a second the app hands (:fit) the frames a
; second it drew, and the rung moves a step at a time: down, less, after
; two seconds running slow; up, more, after three seconds running fast,
; and not for half a minute after it last went down, so it does not go
; back and forth between two. For the first few seconds, and a few seconds
; after (:hold), as when a new world is being made, it is left where it
; is. The app keeps the rung it ended on and starts from it next time.
; Drive, Water, Space and Flight each have one, each its own rungs; or
; two, (Details), one of the CPU's work and one of the GPU's, and only the
; side that holds the frames back moves.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

;the rate under which it is slow and over which it is fast, frames a
;second, unless the app says; how long it is left alone after a start or a hold, how long
;after a step down a step up waits, in microseconds; and how many seconds
;running slow, and fast, move it
(defq +detail_least 50 +detail_most 58 +detail_settle 3000000 +detail_after_down 30000000
	+detail_slow 2 +detail_fast 3)

(defclass Detail (least &optional rung slow_under fast_over) :nil
	; (Detail least [rung slow_under fast_over]) -> detail
	;a ladder of rungs from 0 to least, starting on rung, else 0, slow under
	;slow_under frames a second and fast over fast_over, else the usual
	(def this :least least :rung (max 0 (min least (ifn rung 0)))
		:under (ifn slow_under +detail_least) :over (ifn fast_over +detail_most)
		:slow 0 :fast 0 :down 0 :held (pii-time))

	(defmethod :rung ()
		; (. detail :rung) -> num
		;the rung it is on, 0 all of it to least
		(get :rung this))

	(defmethod :hold ()
		; (. detail :hold) -> detail
		;leave the rung where it is for a few seconds from now
		(def this :held (pii-time) :slow 0 :fast 0)
		this)

	(defmethod :fit (rate)
		; (. detail :fit rate) -> :t | :nil
		;the rung moved to what the last second's rate says, :t if it moved
		(defq now (pii-time) rung (get :rung this) to rung)
		(cond
			((< (- now (get :held this)) +detail_settle)
				(def this :slow 0 :fast 0))
			((< rate (get :under this))
				(def this :fast 0 :slow (inc (get :slow this)))
				(when (and (< rung (get :least this)) (>= (get :slow this) +detail_slow))
					(setq to (inc rung))
					(def this :slow 0 :down now)))
			((>= rate (get :over this))
				(def this :slow 0 :fast (inc (get :fast this)))
				(when (and (> rung 0) (>= (get :fast this) +detail_fast)
						(> (- now (get :down this)) +detail_after_down))
					(setq to (dec rung))
					(def this :fast 0)))
			((def this :slow 0 :fast 0)))
		(def this :rung to)
		(/= to rung))
	)

(defclass Details (cpu_least gpu_least &optional cpu_rung gpu_rung slow_under fast_over) :nil
	; (Details cpu_least gpu_least [cpu_rung gpu_rung slow_under fast_over]) -> details
	;two ladders, (Detail), one of what the CPU does for a frame, building
	;it, how many draws and how far, and one of what the GPU does, how much
	;to a pixel: a machine may have a fast CPU and a slow GPU, or the other
	;way, or both slow or fast. Each frame the app says how long each side
	;took, (:frame), and each second, (:fit), only the side that holds the
	;frames back moves: down, the one that takes the longer; up, the one
	;that takes the shorter, the most room to spare; or the other, if that
	;side has no ladder at all, as an app with knobs of one side only
	;has, or going up, is all of it already. After one moves the other is held a few seconds, so the times
	;settle first
	(def this :cpu (Detail cpu_least cpu_rung slow_under fast_over)
		:gpu (Detail gpu_least gpu_rung slow_under fast_over) :cpu_sum 0 :gpu_sum 0)

	(defmethod :cpu ()
		; (. details :cpu) -> detail
		(get :cpu this))

	(defmethod :gpu ()
		; (. details :gpu) -> detail
		(get :gpu this))

	(defmethod :hold ()
		; (. details :hold) -> details
		(. (get :cpu this) :hold) (. (get :gpu this) :hold)
		this)

	(defmethod :frame (cpu gpu)
		; (. details :frame cpu gpu) -> details
		;how long a frame took of each side, the same units each
		(def this :cpu_sum (+ (get :cpu_sum this) cpu) :gpu_sum (+ (get :gpu_sum this) gpu))
		this)

	(defmethod :fit (rate)
		; (. details :fit rate) -> :nil | :cpu | :gpu
		;the side that holds the frames back fitted to the last second's
		;rate, :cpu or :gpu if its rung moved
		(defq cpu_side (>= (get :cpu_sum this) (get :gpu_sum this)) slow (< rate (get :under (get :cpu this)))
			side (if slow cpu_side (not cpu_side)) ladder (get (if side :cpu :gpu) this))
		;a side with no ladder at all, the other's: an app with knobs of one
		;side only has them do for both, less of what one side does is less
		;of the other's too. Fast, a side already all of it, the other's, so
		;what was let go of comes back whichever side seems to take longer:
		;the GPU's time is to the frame shown, its wait for the display in
		;it. Slow, a ladder that has run out stays, the other side is not
		;what holds the frames back
		(if (or (= (get :least ladder) 0) (and (not slow) (<= (. ladder :rung) 0)))
			(setq side (not side) ladder (get (if side :cpu :gpu) this)))
		(defq other (get (if side :gpu :cpu) this))
		(def this :cpu_sum 0 :gpu_sum 0)
		(when (. ladder :fit rate)
			(. other :hold)
			(if side :cpu :gpu)))
	)

;module
(export-classes '(Detail Details))
(env-pop)
