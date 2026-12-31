(report-header "Robots' school of the threat controller's network: a battle is played and marked, and what was chosen in it is learnt from")

(import "apps/demos/robots/threat_school.inc")

(defq ts_net (chooser-net *threat_models* (chooser-params *threat_models*)))
(bind '(ts_marks ts_runs) (threat-runs ts_net "school" 0 2 2 +side_theirs :self :nil))
(assert-list-eq "a bout's marks are three, each of both" '(2 2 2) (map (const length) ts_marks))
;the numbers are changed where they are
(defq ts_was (cat (first ts_net)))
(bind '(ts_after & ts_many) (threat-learn ts_net ts_runs (const (n2d 0.001)) 1 :nil))
(assert-true "all that was chosen is learnt from" (= (length (filter (const identity) (apply (const cat) ts_runs))) ts_many))
(assert-true "something was, and the net is another for it" (and (> ts_many 0) (some (const /=) (first ts_after) ts_was)))

;those it may be against
(defq ts_ruled (threat-other :rule))
(assert-list-eq "the nearest is no net at all, the rule a weight of each input, for bolts and for missiles" (list :nil (list +rival_size +rival_size))
	(list (threat-other :nearest) (map (const length) (second ts_ruled))))
