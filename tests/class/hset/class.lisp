(report-header "Sets of buckets: a set is itself alone, whatever it holds")

;an environment is one, all Lisp has of it
(defq hh_a (env 4) hh_b (env 4) hh_empty (env 4))
(def hh_a 'hh_x 1)
(def hh_b 'hh_x 1)
(assert-list-eq "they hold the same" (tolist hh_a) (tolist hh_b))
(assert-list-eq "a set is itself, and not another that holds the same" '(:t :nil :nil)
	(list (eql hh_a hh_a) (eql hh_a hh_b) (eql hh_empty (env 4))))
(assert-list-eq "so it is found among others as itself" '(1 0 :nil)
	(list (find hh_b (list hh_a hh_b)) (find hh_a (list hh_a hh_b)) (find hh_empty (list hh_a hh_b))))
(assert-list-eq "its hash is its own, and stays when what it holds does not" '(:t :nil)
	(progn (defq hh_was (hash hh_a)) (def hh_a 'hh_y 2) (list (= hh_was (hash hh_a)) (= hh_was (hash hh_b)))))
