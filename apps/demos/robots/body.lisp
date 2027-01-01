;a child of Robots, that has the bodies and the minds of some of its squad, ./bodies.inc

(import "./bodies.inc")

(defun main ()
	(defq kept (squad-kept))
	;what is made once for this CPU is had before it is asked for anything in a hurry
	(defq course (course-plan "elm" 0) world (. (Jointed) :solids (course-solids course))
		robot (robot-make world +crew_crab (const (doubles 0d 0.1d 0d)) (quat-unity)))
	(robot-mate world)
	(robot-on (mind-make +crew_crab course (robot-net +crew_crab)) world robot +robot_dt 1d 1d)
	(keeper-child (const (* 10 +second)) (# (bodies-on kept %0))))
