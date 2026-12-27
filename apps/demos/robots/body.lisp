;a child of Robots, that has the bodies and the minds of some of its squad, ./bodies.inc

(import "./bodies.inc")

(defun main ()
	(defq kept (list 0 (list :nil) :nil (Fmap)))
	;what is made once for this CPU is had before it is asked for anything in a hurry
	(defq course (course-plan "elm" 0) world (. (Jointed) :solids (course-solids course))
		robot (robot-make world +crew_crab (const (doubles +double_0 +double_1/10 +double_0)) (quat-unity)))
	(robot-mate world)
	(robot-on (mind-make +crew_crab course (robot-net +crew_crab)) world robot +robot_dt +double_1 +double_1)
	(keeper-child 10000000 (# (bodies-on kept %0))))
