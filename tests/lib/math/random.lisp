(report-header "Random: numbers of a seed, of a hash and of none")

(import "lib/math/random.inc")

;of a seed, the same numbers every time, on every node
(assert-true "the next of a state" (eql (str (rnd-next 7)) (str (list (/ (const (n2d 5008469)) +rnd_range) 1282168116))))
(assert-true "picks are the nexts in turn" (eql (first (rnd-picks 7 2)) (first (rnd-next 7))))
(assert-eq "as many as asked" 5 (length (rnd-picks 42 5)))

;of a hash: a cell of a grid, the next of one, and one as a number. What
;the places of a world made as it is wanted are made of: a number here
;changed is a world changed
(assert-eq "a hash of a cell" 610362375 (rnd-hash 1 2 3))
(assert-eq "of a cell below 0" 300749546 (rnd-hash -4 7 0))
(assert-eq "the next of a hash" 1406932606 (rnd-hash-next 12345))
(assert-eq "of one below 0, its low bits" 1043980748 (rnd-hash-next -1))
(assert-eq "a hash as a number" (/ (n2d (>> 610362375 7)) (const (n2d 16777216))) (rnd-hash-unit 610362375))

;of none, the system's
(assert-true "from 0 to 1" (every (# (<= +double_0 %0 +double_1)) (map (lambda (i) (rnd-unit)) '(0 1 2 3 4 5 6 7))))
(assert-true "between two" (every (# (<= +double_3 %0 +double_5)) (map (lambda (i) (rnd-between +double_3 +double_5)) '(0 1 2 3 4 5 6 7))))

;of a name, what a world of one is made of: however it is typed, and of none
(assert-list-eq "the case and the spaces of a name do not matter" (list (rnd-name-seed "first light") (rnd-name-seed "first light"))
	(list (rnd-name-seed "First Light") (rnd-name-seed "  first   LIGHT ")))
(assert-true "but its letters do" (/= (rnd-name-seed "first light") (rnd-name-seed "first lights")))
(assert-list-eq "a name that is empty, or all spaces, has the seed 0" '(0 0) (map (const rnd-name-seed) '("" "   ")))
