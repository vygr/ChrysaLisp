;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Runner, a robot on a course: one of ./crew.inc's, that goes along it by its
; mind, ./mind.inc's, and is put back on its feet where it falls, and helped to
; the next square where it gets no further. Squad, some of them on the one
; course, that see and meet each other.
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
	;those of a squad are put two abreast: how far each is off the middle, and how
	;far apart along the course the twos are, so that all are clear of each other
	+squad_side (n2d 0.65) +squad_apart (n2d 1.7)
	;how far its head turns and how quickly, radians, how much it nods and how
	;often, and how far it hangs
	+look_most (n2d 0.7) +look_rate (n2d 5) +nod_most (n2d 0.05) +nod_rate (n2d 11.3) +nod_down (n2d 0.55))

(defclass Runner (course kind) :nil
	; (Runner course kind) -> runner
	;one of the crew, a +crew, for a course, a list of ./course.inc's pieces, to
	;be put on it
	(def this :course course :kind kind :rig (droid-rig kind) :world (. (Jointed) :solids (course-solids course)) :mind (mind-make kind course (robot-net kind)) :robot :nil :told +told_walk
		:far +double_0 :best +double_0 :clock +double_0 :firm +double_1 :down +double_0 :stuck +double_0 :falls 0 :tries 0 :helped 0 :look +double_0 :nod +double_0)

	(defmethod :put (far &optional side)
		; (. runner :put far [side]) -> runner
		;set on its feet so far along the course, the way it goes, in its middle
		;or so far to its left
		(raise :course :kind :world :mind)
		(mind-put mind far)
		(defq at (course-at course far) ahead (nums-sub (course-at course (+ far +double_1/10)) at)
			round (atan2 (first ahead) (third ahead)))
		(if side (setq at (nums-add at (doubles (* side (cos round)) +double_0 (neg (* side (sin round)))))))
		(. world :clear)
		(def this :robot (robot-make world kind (nums-add at (const (doubles +double_0 +put_up +double_0)))
				(quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) round))
			:far far :best far :down +double_0 :stuck +double_0 :firm +double_1)
		(robot-mate world)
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
		(if (= told +told_limp) (progn (robot-limp world robot) (setq firm +double_0))
			(setq firm (min +double_1 (+ firm (* dt +firm_rate)))))
		(mind-on mind world robot dt (if (= told +told_walk) +double_1 +double_0) (if (/= told +told_limp) (max +firm_least firm)))
		;where it is on the course, and how far off its way it looks, by its mind
		(setq far (mind-keep mind +keep_far))
		(defq at (. world :place 0) axes (quat-axes (. world :turn 0)) long (course-long course) astray (mind-keep mind +keep_astray))
		(setq look (+ look (* (- (max (neg +look_most) (min +look_most astray)) look) (min +double_1 (* dt +look_rate))))
			nod (+ nod (* (- (if (or (> down +double_0) (= told +told_limp)) +nod_down (* +nod_most (sin (* clock +nod_rate)))) nod) (min +double_1 (* dt +look_rate)))))
		(. world :step dt)
		(droid-roll (get :rig this) world robot dt)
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

(defclass Squad (course kinds) :nil
	; (Squad course kinds) -> squad
	;one of each of those kinds, a list, at the start of a course, the first of
	;them at the front
	(def this :runners (map (lambda (kind) (Runner course kind)) kinds))
	(each (# (defq back (- (length kinds) (!) 1))
			(. %0 :put (+ +double_1 (* +squad_apart (n2d (/ back 2)))) (if (= (logand back 1) 0) (neg +squad_side) +squad_side)))
		(get :runners this))

	(defmethod :tell (told)
		; (. squad :tell told) -> squad
		(each (# (. %0 :tell told)) (get :runners this))
		this)

	(defmethod :step (dt)
		; (. squad :step dt) -> squad
		;each met by the nearest of its mates, then all of them on by dt
		(defq runners (get :runners this))
		(squad-meet (map (# (get :mind %0)) runners) (map (# (get :world %0)) runners))
		(each (# (. %0 :step dt)) runners)
		this)
)

;module
(export-symbols '())
(export-classes '(Runner Squad))
(env-pop)
