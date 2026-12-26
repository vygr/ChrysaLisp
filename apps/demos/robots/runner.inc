;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Runner, a robot on a course: ./plain.inc's, that goes along it by its mind,
; ./mind.inc's, and is put back on its feet where it falls, and helped to the
; next square where it gets no further.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./mind.inc")
(import "./droid.inc")

;what a robot is told to do
(enums +told 0
	(enum walk stand limp))

;module
(env-push)

;how long its motors take to come up, seconds; how upright it is, 1
;all of it, or it has fallen, and how far under the floor; how long it lies
;there; how long it may get no further, and how often it may fall at one
;square, before it is helped to the next; how high over the floor it is put
(defq +firm_rate +double_1 +firm_least (n2d 0.08)
	+upright_least (n2d 0.35) +fallen_deep (n2d 0.9) +fallen_most (n2d 1.2) +stuck_most (n2d 7) +tries_most 2 +put_up (n2d 0.05)
	;how far its head turns and how quickly, radians, how much it nods and how
	;often, and how far it hangs
	+look_most (n2d 0.7) +look_rate (n2d 5) +nod_most (n2d 0.05) +nod_rate (n2d 11.3) +nod_down (n2d 0.55))

(defclass Runner (course) :nil
	; (Runner course) -> runner
	;one at the start of a course, a list of ./course.inc's pieces
	(def this :course course :rig (droid-rig) :world (. (Jointed) :solids (course-solids course)) :mind (mind-make course (robot-net)) :robot :nil :told +told_walk
		:far +double_0 :best +double_0 :clock +double_0 :firm +double_1 :down +double_0 :stuck +double_0 :falls 0 :tries 0 :helped 0 :look +double_0 :nod +double_0)

	(defmethod :put (far)
		; (. runner :put far) -> runner
		;set on its feet so far along the course, the way it goes
		(raise :course :world :mind)
		(mind-put mind far)
		(defq at (course-at course far) ahead (nums-sub (course-at course (+ far +double_1/10)) at))
		(. world :clear)
		(def this :robot (plain-make world (nums-add at (const (doubles +double_0 +put_up +double_0)))
				(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (atan2 (first ahead) (third ahead))))
			:far far :best far :down +double_0 :stuck +double_0 :firm +double_1)
		this)

	(defmethod :tell (told)
		; (. runner :tell told) -> runner
		(def this :told told :stuck +double_0)
		this)

	(defmethod :shove (push)
		; (. runner :shove push) -> runner
		;its body hit, newton seconds, in the world
		(. (get :world this) :kick 0 push)
		this)

	(defmethod :place () (. (get :world this) :place 0))

	(defmethod :pose ()
		; (. runner :pose) -> rig
		;its bones as it is now: its head to where it is steered, and nodding
		;as it goes, or hung as it lies or is limp
		(raise :rig :world :robot :look :nod)
		(droid-pose rig world robot look nod))

	(defmethod :step (dt)
		; (. runner :step dt) -> runner
		(raise :course :world :mind :robot :told :far :best :clock :firm :down :stuck :falls :tries :helped :look :nod)
		(setq clock (+ clock dt))
		(if (= told +told_limp) (progn (plain-limp world robot) (setq firm +double_0))
			(setq firm (min +double_1 (+ firm (* dt +firm_rate)))))
		(mind-on mind world robot dt (if (= told +told_walk) +double_1 +double_0) (if (/= told +told_limp) (max +firm_least firm)))
		;where it is on the course, and how far off its way it looks, by its mind
		(setq far (mind-keep mind +keep_far))
		(defq at (. world :place 0) axes (quat-axes (. world :turn 0)) long (course-long course) astray (mind-keep mind +keep_astray))
		(setq look (+ look (* (- (max (neg +look_most) (min +look_most astray)) look) (min +double_1 (* dt +look_rate))))
			nod (+ nod (* (- (if (or (> down +double_0) (= told +told_limp)) +nod_down (* +nod_most (sin (* clock +nod_rate)))) nod) (min +double_1 (* dt +look_rate)))))
		(. world :step dt)
		;fallen, or no further on
		(defq fallen (or (< (second (second axes)) +upright_least) (< (second at) (- (second (course-at course far)) +fallen_deep)))
			down (if (and fallen (/= told +told_limp)) (+ down dt) +double_0)
			stuck (if (or (/= told +told_walk) (> far (+ best +double_1/4))) +double_0 (+ stuck dt)) best (if (= stuck +double_0) far best) to :nil
			;where the square it is on starts
			square (* +piece_long (n2d (n2i (/ far +piece_long)))))
		(cond
			((and (> down +fallen_most) (< (++ tries) +tries_most)) (++ falls) (setq to square))
			((>= (+ far +double_1) long) (setq to +double_1))
			((or (> down +fallen_most) (> stuck +stuck_most))
				(if (> down +fallen_most) (++ falls))
				(++ helped)
				(setq to (+ square +piece_long) tries 0)))
		(if to (setq to (+ to +double_1/4)))
		(lower :far :best :clock :firm :down :stuck :falls :tries :helped)
		(if to (. this :put (if (< to (- long +double_1)) to +double_1)))
		this)
)

;module
(export-symbols '())
(export-classes '(Runner))
(env-pop)
