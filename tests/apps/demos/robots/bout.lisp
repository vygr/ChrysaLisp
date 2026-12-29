(report-header "Robots' battle played whole, and seen by no one: both sides by their own minds, and heard of as it goes")

(import "apps/demos/robots/bout.inc")

;who is asked, by side
(defq *bo_asked* (list) *bo_steps* 0 *bo_sides* (list)
	bo-threat (lambda (name which senses) (push *bo_asked* (list name which)) (list (map (const (lambda (&ignore) +double_0)) senses) (map (const (lambda (&ignore) +double_0)) senses))))
(defq bo_marks (bout-played "bout" 0 2 3 +side_theirs (list bo-threat :ours) (list bo-threat :theirs)
	(lambda (battle hits news)
		(++ *bo_steps*)
		(setq *bo_sides* (map (# (get :side %0)) (get :runners battle))))))
(defq bo-sides (lambda (name) (map (# (elem-get *bo_sides* (second %0))) (filter (# (eql (first %0) name)) *bo_asked*))))
(assert-list-eq "nothing has come of so short a one" '((0 0) (0 0) (0 0)) bo_marks)
(assert-eq "it is heard of at each step" (n2i (/ +double_3 +robot_dt)) *bo_steps*)
(assert-true "both that decide are asked" (and (nempty? (bo-sides :ours)) (nempty? (bo-sides :theirs))))
(assert-true "the one side's for its own robots, whichever that is" (every (# (= %0 +side_theirs)) (bo-sides :ours)))
(assert-true "and the other's for its own" (every (# (= %0 +side_ours)) (bo-sides :theirs)))
