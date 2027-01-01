;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; detail, how much an app draws fitted to what the machine keeps up with
;
; A ladder of rungs, 0 all of it and each rung after less, the app's own
; to say what each is, (Detail); two of them, (Details), one of the CPU's
; work and one of the GPU's, and only the side that holds the frames back
; moves. Once a second the app hands (:fit) the frames a second it drew,
; and a balance gathers how far over or under the middle of its band
; they were: a second far under takes off a lot, one a little under a
; little, one fast puts on. Down a step, less, when the balance is far
; enough under; up, more, when it is far enough over, and further each
; time a step up was soon followed by a step down to where it came from,
; so it is tried less often, that being forgiven as the minutes go by.
; More for the GPU is not tried at all while it has no room for it: a
; frame is shown no faster than the display's, whether it took the GPU a
; tenth of that or all of it, but one it had time in hand for is waited
; for next to not at all, and where it has little many are waited for.
; The balance starts again at each step. For the first few seconds, and
; a few seconds after a step or (:hold), as when a new world is being
; made, it is left where it is. The app keeps the rung it ended on and
; starts from it next time, (:kept). Held, with no rate to keep up, it is all
; of it, (:best), and goes on from the rung it was on after.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

;the rate under which it is slow and over which it is fast, frames a
;second, unless the app says, the band's middle the balance gathers
;from: low enough that a machine a little short of 60 keeps its detail; how long it is left alone after a start, a step or a hold;
;how far under the middle, in half bands, a step down is, and how far
;over a step up; how soon a step down after a step up to there has the
;step up go further next time, the most times it does, and how long
;till each of those is forgiven. Times are in seconds, a (:fit) each
(defq +detail_least 45 +detail_most 60 +detail_settle 3
	+detail_down 2 +detail_up 4 +detail_failed 20 +detail_fails 3 +detail_forgive 60
	;a side that has no ladder is slow: the other's steps down if that takes at
	;least one part in +detail_shares as long, and up if it takes no more than one in
	;+detail_idle, as it is not what is slow
	+detail_shares 2 +detail_idle 4
	;how long in a second, in microseconds, its frames may be waited for by a GPU
	;that has room for more, a fifth of it
	+detail_room 200000)

(defclass Detail (least &optional rung) :nil
	; (Detail least [rung]) -> detail
	;a ladder of rungs from 0 to least, starting on rung, else 0; and of
	;each, how many times a step up to it was soon stepped down from, and
	;when the last
	(defq fails (list))
	(times (inc least) (push fails (list 0 0)))
	(def this :least least :rung (max 0 (min least (ifn rung 0))) :held 0
		:fails fails :up_to -1 :up_at 0 :best :nil)

	(defmethod :rung ()
		; (. detail :rung) -> num
		;the rung it is on, 0 all of it to least
		(if (get :best this) 0 (get :rung this)))

	(defmethod :kept ()
		; (. detail :kept) -> num
		;the rung it goes by as it goes, whatever it is held at
		(get :rung this))

	(defmethod :best (on)
		; (. detail :best :t | :nil) -> detail
		(def this :best on)
		this)

	(defmethod :least ()
		; (. detail :least) -> num
		(get :least this))

	(defmethod :hold (now)
		; (. detail :hold now) -> detail
		;leave the rung where it is for a few seconds from now, in seconds
		(def this :held now)
		this)

	(defmethod :settled? (now)
		; (. detail :settled? now) -> :t | :nil
		(>= (- now (get :held this)) +detail_settle))

	(defmethod :fails (rung now)
		; (. detail :fails rung now) -> num
		;how many times a step up to rung was soon stepped down from, less
		;one for each while since the last
		(bind '(n at) (elem-get (get :fails this) rung))
		(max 0 (- n (/ (- now at) +detail_forgive))))

	(defmethod :down (now)
		; (. detail :down now) -> :t | :nil
		;a step down, less, :t if there was one to take. One soon after a
		;step up to this rung counts against that step up
		(defq rung (get :rung this))
		(when (< rung (get :least this))
			(and (= rung (get :up_to this)) (< (- now (get :up_at this)) +detail_failed)
				(elem-set (get :fails this) rung
					(list (min +detail_fails (inc (. this :fails rung now))) now)))
			(def this :rung (inc rung) :up_to -1)
			:t))

	(defmethod :up (now)
		; (. detail :up now) -> :t | :nil
		;a step up, more, :t if there was one to take
		(defq rung (get :rung this))
		(when (> rung 0)
			(def this :rung (dec rung) :up_to (dec rung) :up_at now)
			:t))

	(defmethod :reach (far now)
		; (. detail :reach far now) -> num
		;how far over the balance is to be for a step up from here: far,
		;twice it for each time a step up to the rung above failed
		(defq rung (get :rung this))
		(if (> rung 0) (* far (<< 1 (. this :fails (dec rung) now))) far))
	)

(defclass Details (cpu_least gpu_least &optional cpu_rung gpu_rung slow_under fast_over) :nil
	; (Details cpu_least gpu_least [cpu_rung gpu_rung slow_under fast_over]) -> details
	;two ladders, (Detail), one of what the CPU does for a frame, building
	;it, how many draws and how far, and one of what the GPU does, how much
	;to a pixel: a machine may have a fast CPU and a slow GPU, or the other
	;way, or both slow or fast. Each frame the app says how long each side
	;took, (:frame), and each second, (:fit), only the side that holds the
	;frames back moves: down, the one that takes the longer; up, the one
	;that takes the shorter, the most room to spare; or the other, going
	;up, if that is all of it already. Where the side that is slow has no ladder at
	;all, as in an app with knobs of one side only, the other steps down if it takes
	;enough of the time for that to help, and if it takes next to none it has back
	;what it let go of. Slow under slow_under frames a
	;second and fast over fast_over, else the usual
	(defq under (ifn slow_under +detail_least) over (ifn fast_over +detail_most) band (/ (- over under) 2))
	(def this :cpu (Detail cpu_least cpu_rung) :gpu (Detail gpu_least gpu_rung) :cpu_sum 0 :gpu_sum 0
		:middle (+ under band) :down (* band +detail_down) :up (* band +detail_up) :balance 0 :now 0)

	(defmethod :status ()
		; (. details :status) -> str
		;how far down each of the two is, for a status line, "" if neither
		(defq cpu (. (get :cpu this) :rung) gpu (. (get :gpu this) :rung))
		(if (> (+ cpu gpu) 0) (cat ", detail less " (str cpu) "/" (str gpu)) ""))

	(defmethod :best (on)
		; (. details :best :t | :nil) -> :t | :nil
		;all of it while it is held, whatever that takes, or as it was. :t if that is a change
		(unless (eql on (. this :best?))
			(. (get :cpu this) :best on) (. (get :gpu this) :best on)
			:t))

	(defmethod :best? ()
		; (. details :best?) -> :t | :nil
		(get :best (get :cpu this)))

	(defmethod :cpu ()
		; (. details :cpu) -> detail
		(get :cpu this))

	(defmethod :gpu ()
		; (. details :gpu) -> detail
		(get :gpu this))

	(defmethod :hold ()
		; (. details :hold) -> details
		(defq now (get :now this))
		(. (get :cpu this) :hold now) (. (get :gpu this) :hold now)
		(def this :balance 0)
		this)

	(defmethod :frame (cpu gpu)
		; (. details :frame cpu gpu) -> details
		;how long a frame took of each side, the same units each
		(def this :cpu_sum (+ (get :cpu_sum this) cpu) :gpu_sum (+ (get :gpu_sum this) gpu))
		this)

	(defmethod :fit (rate)
		; (. details :fit rate) -> :nil | :cpu | :gpu
		;the last second's rate gathered, and a step of the side that holds
		;the frames back if the balance is far enough under or over: :cpu or
		;:gpu if its rung moved. Held at its best it says nothing of that
		(raise :cpu :gpu :cpu_sum :gpu_sum)
		(defq cpu_side (>= cpu_sum gpu_sum) most (max cpu_sum gpu_sum) least (min cpu_sum gpu_sum)
			balance (+ (get :balance this) (- rate (get :middle this))) down (get :down this) side :nil
			now (inc (get :now this)))
		(def this :cpu_sum 0 :gpu_sum 0 :now now)
		(cond
			((. this :best?) (setq balance 0))
			((nand (. cpu :settled? now) (. gpu :settled? now))
				(setq balance 0))
			((<= balance (neg down))
				;a ladder that has run out stays, the other side is not what
				;holds the frames back
				(defq ladder (if cpu_side cpu gpu) none (= (. ladder :least) 0))
				(if none (setq cpu_side (not cpu_side) ladder (if cpu_side cpu gpu)))
				(cond
					((if (or (not none) (>= (* least +detail_shares) most)) (. ladder :down now)
							(and (<= (* least +detail_idle) most) (> (defq rung (. ladder :rung)) 0)
								(= (. ladder :fails (dec rung) now) 0) (. ladder :up now)))
						(setq side (if cpu_side :cpu :gpu)))
					((setq balance (neg down)))))
			((> balance 0)
				;up, the side of the most room; a side all of it already, the
				;other's, so what was let go of comes back whichever side seems
				;to take longer: the GPU's time is to the frame shown, its wait
				;for the display in it
				(defq up_side (not cpu_side) ladder (if up_side cpu gpu))
				(if (or (= (. ladder :least) 0) (<= (. ladder :rung) 0))
					(setq up_side (not up_side) ladder (if up_side cpu gpu)))
				(defq reach (. ladder :reach (get :up this) now))
				(cond
					;all the seconds on the way there had room, or it begins again
					((and (not up_side) (> gpu_sum +detail_room)) (setq balance 0))
					((< balance reach))
					((. ladder :up now) (setq side (if up_side :cpu :gpu)))
					((setq balance reach)))))
		(cond
			(side (. this :hold) side)
			((def this :balance balance) :nil)))
	)

;module
(export-classes '(Detail Details))
(env-pop)
