(report-header "The cube of marching cubes: its corners and its edges are those of a cube")
(import "lib/mesh/cube.inc")

(defq cu_corners +cube_corners cu_edges +cube_edges)
(assert-true "eight corners, each of 0 and 1, no two the one"
	(and (= (length cu_corners) 8) (every (# (every (# (<= 0 %0 1)) %0)) cu_corners)
		(= (length (unique (sort (map (const str) cu_corners)))) 8)))
;an edge joins two that differ along one axis, and each corner has three
(assert-list-eq "twelve edges, each one long" '(1 1 1 1 1 1 1 1 1 1 1 1)
	(map (lambda ((a b)) (reduce (const +) (map (# (abs (- %0 %1))) (elem-get cu_corners a) (elem-get cu_corners b)))) cu_edges))
(assert-list-eq "three at each corner, and no edge twice" '(3 3 3 3 3 3 3 3 12)
	(push (map! (lambda () (defq at (!)) (length (filter (# (find at %0)) cu_edges))) '() 0 8)
		(length (unique (sort (map (lambda ((a b)) (str (min a b) " " (max a b))) cu_edges))))))
(assert-true "0 to 3 round its near face, 4 to 7 behind them"
	(every (lambda ((x y z) (x1 y1 z1)) (and (= z 0) (= z1 1) (= x x1) (= y y1))) (slice cu_corners 0 4) (slice cu_corners 4 8)))
