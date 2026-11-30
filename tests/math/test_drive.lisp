(report-header "Drive: a circuit of any name, its land and road")

(import "apps/demos/drive/chunk.inc")

;names that have taught something: the three the app names; boring, a
;knot of four lobes whose every pick failed, then a knot of three with a
;kink, a cusp where its line doubled back, now one without; albert,
;a figure of eight crossing low; albert1, starting on a bank by a
;bridge; speedway, a loop
(defq dr_names (cat (circuit-names) '("boring" "albert" "albert1" "speedway"))
	dr_circuits (map (# (circuit-make (circuit-seed %0))) dr_names))

(defun dr-near (a b tol)
	(<= (abs (- a b)) tol))

(assert-true "every name makes a circuit" (every (const identity) dr_circuits))
(assert-eq "a name is its key, so the case and spaces of it do not matter"
	(circuit-seed "Round the Bend") (circuit-seed "  round   THE bend "))

;the same name, the same circuit, as a child of the farm makes it
(each (lambda (name c)
		(defq again (circuit-make (circuit-seed name)))
		(assert-true (cat name " is made the same again")
			(and (= (. c :find :n) (. again :find :n)) (= (. c :find :tries) (. again :find :tries))
				(= +double_0 (nums-dot (defq d (nums-sub (. c :find :hs) (. again :find :hs))) d)))))
	dr_names dr_circuits)

(each (lambda (name c)
		(defq n (. c :find :n) xs (. c :find :xs) zs (. c :find :zs) step (. c :find :step)
			dx (- (first xs) (last xs)) dz (- (first zs) (last zs)))
		(assert-true (cat name " closes on itself, its last sample a step from its first")
			(dr-near (sqrt (+ (* dx dx) (* dz dz))) step (* step +double_1/2)))
		(assert-eq (cat name " crosses itself once fewer than its lobes")
			(max 0 (dec (. c :find :lobes))) (length (. c :find :crosses)))
		(assert-true (cat name " never turns back on itself, boring once did")
			(circuit-smooth? xs zs))
		(assert-true (cat name " is a loop with no lobes or a knot with some")
			(eql (= (. c :find :lobes) 0) (eql (. c :find :shape) :loop))))
	dr_names dr_circuits)

;a chunk of land by the start: its box holds the road there, and the land
;at the road's middle is just under it
(each (lambda (name c)
		(defq s (. c :find :start) x (elem-get (. c :find :xs) s) z (elem-get (. c :find :zs) s)
			h (elem-get (. c :find :hs) s) size +chunk_base)
		(bind '(box mesh places) (chunk-land c 0 (n2i (floor (/ x size))) (n2i (floor (/ z size)))))
		(bind '(x0 y0 z0 x1 y1 z1) box)
		(assert-true (cat name "'s chunk at the start holds it")
			(and (<= x0 x x1) (<= z0 z z1) (< y0 h) (< (- h +double_3) y1)))
		(assert-eq (cat name "'s land is a whole number of vertices") 0 (% (length mesh) +land_floats))
		(assert-eq (cat name "'s trees, a list of each kind") +tree_kinds (length places)))
	dr_names dr_circuits)

;its road, every piece, a whole number of vertices, each box holding its
;samples
(each (lambda (name c)
		(defq n (. c :find :n) pieces (/ (+ n (dec +road_piece)) +road_piece) good :t)
		(times pieces
			(bind '(box mesh) (chunk-road c (!)))
			(bind '(x0 y0 z0 x1 y1 z1) box)
			(defq i (* (!) +road_piece) x (elem-get (. c :find :xs) i) z (elem-get (. c :find :zs) i))
			(unless (and (= 0 (% (length mesh) +road_floats)) (> (length mesh) 0) (<= x0 x x1) (<= z0 z z1))
				(setq good :nil)))
		(assert-true (cat name "'s road, every piece whole and in its box") good))
	dr_names dr_circuits)
