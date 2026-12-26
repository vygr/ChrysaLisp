;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A race of the squad, ./runner.inc: so many times round the course, from a
; grid at its start. They stand at it a little, go, and it is over once all
; are home or the last of them have been waited for long enough; then there is
; another, those who came in last at the front. Who is where in it is
; (. race :order). It knows of no view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./runner.inc")

;how a race is: they stand at the grid, they are off, it is won and done
(enums +heat 0
	(enum ready on over))

;module
(env-push)

;how long they stand at the grid, how long after the first the rest are waited
;for, and how long who won is on show, seconds
(defq +ready_long +double_3 +late_most (n2d 60) +over_long +double_8)
;module

(defclass Race (squad laps) :nil
	; (Race squad laps) -> race
	;of a squad as it is at the start, so many times round
	(def this :squad squad :laps laps :number 1 :stage +heat_ready :left +ready_long :clock +double_0 :home (list))

	(defmethod :order ()
		; (. race :order) -> (num ...)
		;the squad by their numbers, the first of them first: those who are home as
		;they came in, then by how far each has gone
		(raise :squad :home)
		(defq runners (get :runners squad) gone (lambda (which) (defq runner (elem-get runners which)) (list (get :laps runner) (get :far runner))))
		(cat (map (const first) home) (sort (filter (# (not (some (lambda ((which &ignore)) (= which %0)) home))) (map! (const !) '() 0 (length runners)))
			(lambda (a b)
				(bind '(laps_a far_a) (gone a))
				(bind '(laps_b far_b) (gone b))
				(cond ((/= laps_a laps_b) (- laps_b laps_a)) ((> far_a far_b) -1) ((< far_a far_b) 1) (0))))))

	(defmethod :time_of (which)
		; (. race :time_of which) -> :nil | seconds
		;how long it took one of them, once it is home
		(some (lambda ((one took)) (if (= one which) took)) (get :home this)))

	(defmethod :again (&optional order)
		; (. race :again [order]) -> race
		;another, from the grid, in an order, the first at the front, or that which
		;they are in now the other way round
		(raise :squad :number)
		(. squad :grid (ifn order (reverse (. this :order))))
		(def this :number (inc number) :stage +heat_ready :left +ready_long :clock +double_0 :home (list))
		this)

	(defmethod :step (dt)
		; (. race :step dt) -> :t | :nil
		;on by dt, once the squad has been, and is it at another +heat by that
		(raise :squad :laps :stage :left :clock :home)
		(defq was stage)
		(if (= stage +heat_on)
			(progn
				(setq clock (+ clock dt))
				(each (# (and (>= (get :laps %0) laps) (not (. this :time_of (!))) (push home (list (!) clock)))) (get :runners squad))
				(if (or (= (length home) (length (get :runners squad))) (and (nempty? home) (> clock (+ (second (first home)) +late_most))))
					(setq stage +heat_over left +over_long)))
			(if (<= (setq left (- left dt)) +double_0) (setq stage (if (= stage +heat_ready) +heat_on +heat_ready))))
		(lower :stage :left :clock)
		;what came of the last is there till the next is at the grid
		(and (= was +heat_over) (= stage +heat_ready) (. this :again))
		(/= stage was))
)

(defun time-text (seconds)
	; (time-text seconds) -> str
	;to a tenth, and with its minutes if there are any: 41.2, 1:04.5
	(defq tenths (n2i (* seconds +double_10)) whole (/ tenths 10))
	(cat (if (>= whole 60) (cat (str (/ whole 60)) ":" (pad (str (% whole 60)) 2 "0")) (str whole)) "." (str (% tenths 10))))

;module
(export-symbols '(time-text))
(export-classes '(Race))
(env-pop)
