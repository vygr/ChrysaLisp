(report-header "Twist")
(import "apps/games/twist/match.inc")
(import "apps/games/twist/sets.inc")
(import "apps/games/twist/solve.inc")

(defq m (Match))

(defun twist-order (kind way)
	; (twist-order kind str) -> num
	;how many times turns are made, one after the other, till the puzzle is as it was
	(. m :start (list kind '()) '())
	(defq turns (map (# (. m :turn_named %0)) (split way " ")) many 1)
	(each (# (. m :play %0)) turns)
	(while (notevery (# (= %0 0)) (get :mind m))
		(++ many)
		(each (# (. m :play %0)) turns))
	many)

;what is known of a cube: the order of some turns of it. The last two are 63 and 105 of its corners and edges, and four
;times that till the middles are as they were as well
(assert-list-eq "orders of a 3x3x3" '(4 6 252 420) (map (# (twist-order 1 %0)) '("R" "R U R' U'" "R U'" "R U")))

(defun twist-unsolved (kind turn_it)
	; (twist-unsolved kind :t|:nil) -> (str ...)
	;of puzzles mixed, and if so then all their layers turned, the middle ones too, those the solver leaves unsolved
	(filter (const identity) (map! (lambda ()
		(. (. m :start (list kind '()) '()) :start :mixed '())
		(if turn_it (times 30 (. m :play (random (length (get :turns m))))))
		(defq mixed (. m :write))
		(each (# (. m :play %0)) (twist-solve kind (get :mind m) 0))
		(if (twist-solved? (get :pieces m) (get :mind m)) :nil mixed)) '() 0 3)))

(assert-list-eq "a 2x2x2 solved" '() (twist-unsolved 0 :t))
(assert-list-eq "a 3x3x3 solved" '() (twist-unsolved 1 :nil))
(assert-list-eq "a 3x3x3 solved, however it is held" '() (twist-unsolved 1 :t))
