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
; Drive, Water, Space and Flight each have one, each its own rungs.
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

;module
(export-classes '(Detail))
(env-pop)
