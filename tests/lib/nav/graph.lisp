(report-header "Graphs: links of one way, and the least route by any costs; the rest is in lib/nav/nav")
(import "lib/nav/graph.inc")
(import "lib/consts/numbers.inc")

(defun ng-places (n)
	; (ng-places n) -> graph
	;n places a unit apart along x
	(defq g (graph))
	(times n (graph-node g (doubles (n2d (!)) +double_0 +double_0)))
	g)

(defq ng_empty (graph))
(assert-list-eq "no places, none nearest, a node's number is its place in it" '((0 :nil) (0 1)) (list
	(list (graph-size ng_empty) (graph-nearest ng_empty (doubles +double_0 +double_0 +double_0)))
	(list (graph-node ng_empty (doubles +double_0 +double_0 +double_0))
	(graph-node ng_empty (doubles +double_1 +double_0 +double_0)))))

(defq ng_g (ng-places 5))
(graph-link ng_g 0 1) (graph-link ng_g 0 1) (graph-link ng_g 1 2 :t)
(assert-list-eq "linked twice, there the once, and one way is of the one" '((1) (0 2) ())
	(map (# (graph-links ng_g %0)) '(0 1 2)))
(assert-list-eq "along a way of one, and not back" '((0 1 2) :nil) (list (graph-route ng_g 0 2) (graph-route ng_g 2 0)))
(graph-link ng_g 2 1) (graph-unlink ng_g 1 2 :t)
(assert-list-eq "unlinked one way, the other stays, one not linked unlinked is as it was" '(((0) (1)) ((0) (1))) (list
	(map (# (graph-links ng_g %0)) '(1 2))
	(progn (graph-unlink ng_g 1 4) (map (# (graph-links ng_g %0)) '(1 2)))))
(assert-list-eq "the places of a route" '(0 3) (map (# (n2i (first %0))) (graph-places ng_g '(0 3))))

;twelve places in one spot, so the way on is guessed as nothing, each
;linked to three others at a cost of its own: the least from the first to
;each, against that of every link tried till none makes it less
(defq ng_n 12 ng_none 1000000 ng_all (graph) ng_cost (lambda (a b) (inc (% (+ (* a 7) (* b 11) (* a b 5)) 23))))
(times ng_n (graph-node ng_all (doubles +double_0 +double_0 +double_0)))
(times ng_n (defq a (!)) (each (# (graph-link ng_all a (% (+ (* a %0) %0 1) ng_n) :t)) '(2 3 5)))
(defq ng_least (map! (lambda () (if (= (!) 0) 0 ng_none)) '() 0 ng_n))
(times ng_n (times ng_n (defq a (!))
	(each (lambda (b) (elem-set ng_least b (min (elem-get ng_least b) (+ (elem-get ng_least a) (ng_cost a b))))) (graph-links ng_all a))))
(defun ng-took (route)
	; (ng-took route) -> num
	(if route (reduce! (lambda (sum a b) (+ sum (ng_cost a b))) (list (most route) (rest route)) 0) ng_none))
(assert-list-eq "the least by any costs" ng_least
	(map! (# (ng-took (graph-route ng_all 0 (!) (lambda (g a b) (n2d (ng_cost a b)))))) '() 0 ng_n))

;five places along x, and a ring of four of them
(assert-list-eq "the nearest, and the nearest of those that will do" '(3 1)
	(list (graph-nearest ng_g (doubles (const (n2d 3.3)) +double_0 +double_1)) (graph-nearest ng_g (doubles (const (n2d 3.3)) +double_0 +double_1) (lambda (g n) (< n 2)))))
(defq ng_ring (ng-places 4))
(times 4 (graph-link ng_ring (!) (% (inc (!)) 4)))
(assert-list-eq "a link shut by a cost of none is gone round, and all of them shut there is no way" '((0 3 2 1) :nil)
	(list (graph-route ng_ring 0 1 (lambda (g a b) (if (= (+ a b) 1) :nil +double_1))) (graph-route ng_ring 0 1 (lambda (g a b) :nil))))
(graph-unlink ng_ring 0 1)
(assert-list-eq "unlinked it is gone from both, and gone round" '((3) (2) (0 3 2 1))
	(list (graph-links ng_ring 0) (graph-links ng_ring 1) (graph-route ng_ring 0 1)))
