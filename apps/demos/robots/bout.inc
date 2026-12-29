;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A battle played whole, with its drones and its packs, and seen by no one: for the
; school of the threat controller, ./threat_school.inc, and to measure one against
; another.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./fight.inc")
(import "./packs.inc")
(import "./minds.inc")

;how a bout went, of the one side and then of the other: cores brought
;home, cores taken, and how many were done for by it
(enums +bout_mark 0
	(enum goals taken downs))

(defun bout-played (name grade drones_many secs side ours theirs &optional on_hits)
	; (bout-played name grade drones_many secs side ours theirs [on_hits]) -> marks
	;so many seconds of a battle, the one side shooting by a decide, (Threats), :nil the
	;nearest, and the other so, all of them
	;started anew if a match is won. (on_hits battle hits news) hears what struck,
	;(. fight :hits), each end that no shot made among it, of no harm, and (. battle :news), each step
	(defq arena (Arena name grade) battle (Battle arena (teams-draft name grade)) drones (Swarm arena (rnd-name-seed name)) packs (Packs (get :pieces arena))
		minds (if (= side +side_ours) (list ours theirs) (list theirs ours))
		judges (map (# (if %0 (Threats battle drones %0))) minds)
		fight (. (Fight battle drones packs :nil judges) :many drones_many +double_0) runners (get :runners battle)
		marks (map (const (lambda (&ignore) (list 0 0))) '(0 1 2)) mark (lambda (what whose) (defq both (elem-get marks what) which (if (= whose side) 0 1)) (elem-set both which (inc (elem-get both which)))))
	(def battle :packs packs)
	(. battle :tell +told_walk)
	(def battle :left +double_0)
	(times (n2i (/ (n2d secs) +robot_dt))
		(defq up (map (# (= (get :wreck %0) +double_0)) runners))
		(task-slice)
		(. battle :step +robot_dt)
		(defq news (. battle :news))
		(. drones :step +robot_dt +double_0 (map (# (. %0 :place)) runners))
		(. fight :step +robot_dt)
		(. fight :deeds)
		(defq hits (. fight :hits))
		;one that went over the edge, or was given up on, was ended by no shot
		(each (lambda (runner was)
			(defq which (!))
			(and was (/= (get :wreck runner) +double_0) (notany (# (and (eql (second %0) which) (last %0))) hits)
				(push hits (list :nil which +double_0 :t)))) runners up)
		(each (lambda ((what whose &ignore)) (cond ((= what +news_scored) (mark +bout_mark_goals whose)) ((= what +news_taken) (mark +bout_mark_taken (other-side whose))))) news)
		(each (lambda ((by of harm ends)) (and by of ends (mark +bout_mark_downs (other-side (get :side (elem-get runners of)))))) hits)
		(if on_hits (on_hits battle hits news)))
	marks)
