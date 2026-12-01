(report-header "Drive: a circuit of any name, its land and road")

(import "apps/demos/drive/chunk.inc")

;names that have taught something: three the app once named; boring,
;a knot of four lobes whose every pick failed, then a knot of three with a
;kink, a cusp where its line doubled back, now a ring of five crossings,
;one over a tunnel; albert, a figure of eight crossing low; albert1,
;starting on a bank by a bridge; speedway, a loop; blue, a ring of three;
;gamma, a knot whose tree stood through a portal's face
(defq dr_names '("Round the Bend" "Hairpin Hill" "Ridge" "boring" "albert" "albert1" "speedway" "blue" "gamma")
	dr_circuits (map (# (circuit-make (circuit-seed %0))) dr_names))

;how far from a portal's face, along the road and across it, no tree is
(defq +dr_face_along (n2d 7) +dr_face_across (n2d 29))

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
		(assert-eq (cat name " crosses itself as its shape says, a knot once fewer than its lobes, a ring as many")
			(circuit-crossings (. c :find :shape) (. c :find :lobes)) (length (. c :find :crosses)))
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

;nothing of the land in a tunnel's tube, (tube-top), at any level of
;near: over it the land
;stands clear of its arch, the road over at a crossing high enough, and a
;skirt at a chunk's edge stops at the arch, boring's once hung into it
(each (lambda (name c)
		(defq xs (. c :find :xs) zs (. c :find :zs) hs (. c :find :hs) n (. c :find :n)
			tunnels (first (chunk-tunnels c)) mouths (map (const first) (second (chunk-tunnels c))) ks (list) good :t
			side (+ (* (. c :find :width) +double_1/2) +double_3) side2 (* side side))
		(times n (if (> (elem-get tunnels (!)) +double_0) (push ks (!))))
		(each (lambda (level)
				(defq size (* +chunk_base (n2d (<< 1 level))) keys (Fmap 31))
				(each (lambda (k)
						(defq cx (n2i (floor (/ (elem-get xs k) size))) cz (n2i (floor (/ (elem-get zs k) size))))
						(. keys :insert (sym (cat (str cx) " " (str cz))) (list cx cz)))
					ks)
				(. keys :each (lambda (key (cx cz))
					(defq mesh (second (chunk-land c level cx cz)))
					(each! (lambda ()
							(defq o (* +land_floats (!)) x (elem-get mesh o) y (elem-get mesh (inc o)) z (elem-get mesh (+ o 2))
								near side2 at :nil)
							;the tunnel's sample nearest, within the tube's width
							(each (lambda (k)
									(defq dx (- x (elem-get xs k)) dz (- z (elem-get zs k)) d (+ (* dx dx) (* dz dz)))
									(if (< d near) (setq near d at k)))
								ks)
							;not at its mouths, where the land comes down to the road, and
							;under its arch there, the plan's way off its nearest sample
							(and at (notany (# (< (abs (- %0 at)) 4)) mouths)
								(defq top (tube-top c (sqrt near)))
								(< (- y (elem-get hs at)) (- top +double_1/4)) (setq good :nil)))
						'() 0 (/ (length mesh) +land_floats)))))
			'(0 1 2 3))
		(assert-true (cat name "'s land is clear of its tunnels' tubes") good))
	dr_names dr_circuits)

;no portal of a tunnel by a crossing, on either road: a crossing near a
;tunnel along the road under is over it, the tunnel reaching past it, and
;the road over then needs no bridge; boring's once had a bridge's deck and
;a portal's face a few metres apart
(each (lambda (name c)
		(defq n (. c :find :n) portals (map (const first) (second (chunk-tunnels c))))
		(assert-true (cat name "'s portals stand clear of its crossings")
			(every (lambda ((i j))
					(notany (lambda (p) (or (< (circuit-apart p i n) 10) (< (circuit-apart p j n) 10))) portals))
				(. c :find :crosses))))
	dr_names dr_circuits)

;no tree by a portal's face, in front of it, behind it or past its sides,
;its crown through the face, gamma's once
(each (lambda (name c)
		(defq xs (. c :find :xs) zs (. c :find :zs) txs (. c :find :txs) tzs (. c :find :tzs) good :t)
		(each (lambda ((p &ignore))
				(defq places (third (chunk-land c 0 (n2i (floor (/ (elem-get xs p) +chunk_base))) (n2i (floor (/ (elem-get zs p) +chunk_base))))))
				(each (lambda (kind)
						(each! (lambda ()
								(defq o (* 11 (!)) dx (- (n2d (elem-get kind o)) (elem-get xs p)) dz (- (n2d (elem-get kind (+ o 2))) (elem-get zs p)))
								(and (< (abs (+ (* dx (elem-get txs p)) (* dz (elem-get tzs p)))) +dr_face_along)
									(< (abs (- (* dx (elem-get tzs p)) (* dz (elem-get txs p)))) +dr_face_across)
									(setq good :nil)))
							'() 0 (/ (length kind) 11)))
					places))
			(second (chunk-tunnels c)))
		(assert-true (cat name "'s trees stand clear of its portals' faces") good))
	dr_names dr_circuits)
