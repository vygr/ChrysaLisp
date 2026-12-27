(report-header "Robots' bodies on other nodes: to the bit as they are here")

(import "apps/demos/robots/runner.inc")
(import "apps/demos/robots/bodies.inc")

;what a child does, done here with no message: a squad on by itself, and another whose
;bodies are packed, worked out by (bodies-on) and unpacked, as by one child
(defclass Direct () :nil
	(def this :kept (list 0 (list :nil) :nil (Fmap)) :asked (list) :late 0)
	(defmethod :up () (list 1))
	(defmethod :ask (keys bodies) (def this :asked keys :bodies bodies) this)
	(defmethod :take (&ignore)
		(def this :late (dec (get :late this)))
		(map (# (if (/= (get :late this) 0) (bodies-on (get :kept this) %0))) (get :bodies this))))

(defq bd_squad (lambda () (. (Squad (course-plan "oak" 1) (slice +squad_first 0 3)) :tell +told_walk)) bd_dt (const (/ +double_1 (n2d 60)))
	bd_here (bd_squad) bd_there (bd_squad) bd_child (Direct) bd_all (# (map (# (list (. (get :world %0) :state) (elem-get (get :mind %0) +mind_keeps) (get :far %0) (get :falls %0))) (get :runners %0)))
	bd_steps (lambda (n) (times n (. bd_here :step bd_dt) (. bd_there :step bd_dt))))
(def bd_there :bodies (Bodies bd_child))
(bd_steps 40)
(assert-eq "they are as those worked out here" (str (bd_all bd_here)) (str (bd_all bd_there)))
;put down somewhere else, both the same
(each (# (. (first (get :runners %0)) :put +double_9)) (list bd_here bd_there))
(bd_steps 20)
(assert-eq "one put down goes on the same" (str (bd_all bd_here)) (str (bd_all bd_there)))
;no answer in time: that step is done here, but what its feet had hold of was the child's
(def bd_child :late 5)
(bd_steps 10)
(assert-true "with an answer missed it goes on from where it was"
	(every (# (< (vec-dist (. %0 :place) (. %1 :place)) +double_1/10)) (get :runners bd_here) (get :runners bd_there)))
(assert-true "they got on" (every (# (> (get :far %0) +double_1)) (get :runners bd_there)))
