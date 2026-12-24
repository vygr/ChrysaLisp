(report-header "Drive: a circuit of any name, its road and its land")

(import "apps/demos/drive/chunk.inc")
(import "apps/demos/drive/race.inc")
(import "lib/mesh/check.inc")

;names that have taught something: three the app once named; boring,
;a knot of four lobes whose every pick failed, then a knot of three with a
;kink, a cusp where its line doubled back, now a ring of five crossings,
;one over a tunnel; albert, a figure of eight crossing low; albert1,
;starting on a bank by a bridge; speedway, a loop; blue, a ring of three;
;gamma, a knot whose tree stood through a portal's face
(defq dr_names '("Round the Bend" "Hairpin Hill" "Ridge" "boring" "albert" "albert1" "speedway" "blue" "gamma")
	dr_circuits (map (# (circuit-make (rnd-name-seed %0))) dr_names))

(defun dr-near (a b tol)
	(<= (abs (- a b)) tol))

(assert-true "every name makes a circuit" (every (const identity) dr_circuits))
(assert-eq "a name is its key, so the case and spaces of it do not matter"
	(rnd-name-seed "Round the Bend") (rnd-name-seed "  round   THE bend "))

;the same name, the same circuit, as a child of the farm makes it
(each (lambda (name c)
		(defq again (circuit-make (rnd-name-seed name)))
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
			(curve-smooth? xs zs +kink_cos))
		(assert-true (cat name " is a loop with no lobes or a knot with some")
			(eql (= (. c :find :lobes) 0) (eql (. c :find :shape) :loop))))
	dr_names dr_circuits)

;its height its own, of the seed: never steeper than its grade, no crest
;or dip sharper than +dr_crest, and the road over a crossing clear of the
;road under by +cross_clear, or +stack_clear over a tunnel
(defq +dr_crest (n2d 500) +dr_cm (n2d 0.01) +dr_grade_room (n2d 1.01)
	+dr_off_x (n2d 37) +dr_off_z (n2d 23) +dr_roof (n2d 8.5) +dr_ahead (n2d 100))
(each (lambda (name c)
		(defq hs (. c :find :hs) n (. c :find :n) step (. c :find :step)
			grade (elem-get (circuit-spec (. c :find :seed)) +circuit_spec_grade) steep +double_0 sharp +double_0)
		(times n
			(defq a (elem-get hs (% (+ (!) n -1) n)) b (elem-get hs (!)) d (elem-get hs (% (inc (!)) n)))
			(setq steep (max steep (abs (/ (- d a) (* +double_2 step))))
				sharp (max sharp (abs (/ (- (+ a d) (* +double_2 b)) (* step step))))))
		(assert-true (cat name " is never steeper than its grade") (<= steep (* grade +dr_grade_room)))
		(assert-true (cat name " has no crest or dip too sharp") (<= sharp (/ +double_1 +dr_crest)))
		(assert-true (cat name "'s roads clear each other where they cross, more over a tunnel")
			(every (lambda ((i j) kind)
					(>= (abs (- (elem-get hs i) (elem-get hs j))) (- (if (eql kind :stack) +stack_clear +cross_clear) +dr_cm)))
				(. c :find :crosses) (. c :find :cross_kinds))))
	dr_names dr_circuits)

;its tunnels and bridges, of the seed, each keeping clear of its
;crossings, its start, its traps and each other, so every meeting of two
;things is one that was made to be, a crossing's bridge and walls
(defun dr-apart (a i0 i1 n)
	;how far sample a is from a run i0 to i1 round a loop of n
	(defq a (% (+ a n n) n) i0 (% (+ i0 n n) n) len (- i1 i0) d (% (+ (- a i0) n n) n))
	(if (<= d len) 0 (min (- d len) (- n d))))
(each (lambda (name c)
		(defq n (. c :find :n) runs (map (lambda ((& i0 i1)) (list i0 i1)) (. c :find :structures)) good :t)
		(each (lambda ((i0 i1))
				(each (lambda ((i j)) (if (< (min (dr-apart i i0 i1 n) (dr-apart j i0 i1 n)) +structure_clear) (setq good :nil)))
					(. c :find :crosses))
				(if (< (dr-apart (. c :find :start) i0 i1 n) +structure_clear) (setq good :nil))
				(each (lambda ((g0 g1 &ignore))
						(and (< (dr-apart g0 i0 i1 n) +structure_clear) (< (dr-apart g1 i0 i1 n) +structure_clear) (setq good :nil))
						(if (< (min (dr-apart i0 g0 g1 n) (dr-apart i1 g0 g1 n)) +structure_clear) (setq good :nil)))
					(. c :find :gravel)))
			runs)
		(assert-true (cat name "'s tunnels and bridges keep clear of all else") good))
	dr_names dr_circuits)

;a car's body and its wheels, car.inc, at each level of detail: every
;triangle of a part there is, wound the way its normals point, as it is
;drawn culled, and no bigger than a car; and no more of them than it may
;have, a frame draws a field of them
(import "apps/demos/drive/car.inc")
(defq +dr_vert 7 +dr_long (n2d 3))
(defun dr-mesh-good (verts)
	; (dr-mesh-good verts) -> :t | :nil
	(every (lambda (tri)
			(defq tri (nums-convert tri (doubles)) a (slice tri 0 3) b (slice tri 7 10) c (slice tri 14 17)
				face (vec-cross-3d (nums-sub b a) (nums-sub c a)) n (nums-add (slice tri 3 6) (nums-add (slice tri 10 13) (slice tri 17 20))))
			(and (>= (nums-dot face n) +double_0) (< (reduce max (map (const abs) a)) +dr_long)
				(<= 0 (n2i (elem-get tri 6)) +part_band)))
		(partition (push (floats) verts) (* 3 +dr_vert))))
(each (lambda (body wheel)
		(defq level (!) tris (lambda (verts) (/ (length verts) (* 3 +dr_vert +int_size)))
			b (car-body-verts level) f (car-wheel-verts level +tyre_front) r (car-wheel-verts level +tyre_rear))
		(assert-true (cat "a car's body at level " (str level)) (dr-mesh-good b))
		(assert-true (cat "its wheels at level " (str level)) (and (dr-mesh-good f) (dr-mesh-good r)))
		(assert-true (cat "its triangles at level " (str level)) (and (<= (tris b) body) (<= (tris f) wheel) (<= (tris r) wheel))))
	'(6700 2400 850) '(1050 640 300))

;each kind of tree, (tree-unit), at each level of detail: a whole number
;of triangles, fewer the further off, but enough far off to be a shape
;with a crown all round, in the cube it is made in
(times +tree_kinds
	(defq kind (!) counts (map (# (length (tree-unit kind %0))) '(0 1 2)))
	(assert-true (cat "tree " (str kind) " whole triangles at each level") (every (# (= (% %0 (* 3 +tree_unit)) 0)) counts))
	(assert-true (cat "tree " (str kind) " simpler further off") (> (first counts) (second counts) (third counts)))
	(assert-true (cat "tree " (str kind) " still a shape far off") (>= (third counts) (* 12 3 +tree_unit)))
	(assert-true (cat "tree " (str kind) " in its cube")
		(every (# (< (reduce! (# (max %0 (abs (n2d %1)))) (list %0) +double_0 0 3) +double_1))
			(filter (# (= (elem-get %0 6) +float_0)) (partition (tree-unit kind 0) +tree_unit)))))

;its land, back now, fitted to the track: a chunk at the start holding the
;road there, its land just under the road, a whole number of vertices,
;a list of each kind of tree; the land the same at every level, a place
;of a chunk and of the chunk a level up there the same height; over
;each tunnel, away from its portals, the land over the tube's roof; and
;all round, out of the tunnels and their portals' blocks, the land
;under the road's middle
(each (lambda (name c)
		(defq s (. c :find :start) x (elem-get (. c :find :xs) s) z (elem-get (. c :find :zs) s)
			h (elem-get (. c :find :hs) s) size +chunk_base)
		(bind '(box mesh places) (chunk-land c 0 (n2i (floor (/ x size))) (n2i (floor (/ z size)))))
		(bind '(x0 y0 z0 x1 y1 z1) box)
		(assert-true (cat name "'s chunk at the start holds it")
			(and (<= x0 x x1) (<= z0 z z1) (< y0 h) (< (- h +double_3) y1)))
		(assert-eq (cat name "'s land is a whole number of vertices") 0 (% (length mesh) +land_floats))
		(assert-eq (cat name "'s trees, a list of each kind") +tree_kinds (length places))
		(defq under (land-at c x z))
		(assert-true (cat name "'s land just under its road") (and (< under h) (> under (- h +double_1))))
		(defq a (land-at c (+ x +dr_off_x) (+ z +dr_off_z)) b (land-at c (+ x +dr_off_x) (+ z +dr_off_z)))
		(assert-true (cat name "'s land the same each time it is asked") (= a b))
		(bind '(flags &ignore) (chunk-tunnels c))
		(defq n (. c :find :n) hs (. c :find :hs) xs (. c :find :xs) zs (. c :find :zs) good :t)
		(each (lambda (in_tube x z h) (and (= 0 (% (!) 7)) (> in_tube +double_0)
					(> (elem-get flags (% (+ (!) 12) n)) +double_0) (> (elem-get flags (% (+ (!) n -12) n)) +double_0)
					(< (land-at c x z) (+ h +dr_roof))
					(setq good :nil)))
			flags xs zs hs)
		(assert-true (cat name "'s land is over its tunnels' roofs") good)
		(setq good :t)
		(times n (defq i (!))
			(and (= 0 (% i 7))
				(every (# (<= (elem-get flags (% (+ i %0 n) n)) +double_0)) '(-4 0 4))
				(>= (land-at c (elem-get xs i) (elem-get zs i)) (elem-get hs i))
				(setq good :nil)))
		(assert-true (cat name "'s land is under its road all round") good))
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

;the furniture swept along the track, (chunk-swept), each run of it in a
;piece a closed solid of its own, no edge open or doubled, each triangle
;turned as its normal says: the track's bed, its kerbs and gravel, the
;barriers. Every piece of three that have all of it
(each (lambda (name)
		(defq c (circuit-make (rnd-name-seed name)) n (. c :find :n) p 0 bad (list))
		(while (< (* p +road_piece) n)
			(each (lambda ((kit &ignore))
					(defq verts (solid-verts kit))
					(bind '(open doubled) (mesh-edges verts +road_floats))
					(unless (and (= open 0) (= doubled 0) (= (mesh-misturned verts +road_floats) 0))
						(push bad p)))
				(chunk-swept c p))
			(setq p (inc p)))
		(assert-list-eq (cat name "'s swept furniture, every run a closed solid wound right") '() bad))
	'("boring" "Hairpin Hill" "albert"))

;each piece of the road makes its furniture only for its own samples, so a
;run, a block, a column, over the end of one piece is made a part by each,
;never whole by both, and nothing is made twice
(each (lambda (name)
		(defq c (circuit-make (rnd-name-seed name)) n (. c :find :n) p 0 bad (list))
		(while (< (* p +road_piece) n)
			(defq s0 (* p +road_piece) s1 (min n (+ s0 +road_piece)))
			(each (lambda ((& from to))
					(unless (<= s0 from to s1) (push bad (list p from to))))
				(chunk-swept c p))
			(setq p (inc p)))
		(assert-list-eq (cat name "'s furniture, each piece's only of its own samples") '() bad))
	'("boring" "Hairpin Hill" "albert"))

;each stand's aisles at its ends and evenly between, its sections of seats
;no longer than +stand_aisle_apart, so two stands met as one have their
;aisles laid out afresh
(each (lambda (name c)
		(defq n (. c :find :n) bad (list))
		(each (lambda (at)
				(defq aisles (list))
				(each (lambda (f) (if (> f +double_1) (push aisles (!)))) at)
				(each! (lambda (a)
						(defq b (elem-get aisles (inc (!))) same :t)
						;aisles of one stand, seats all the way between
						(each! (lambda () (if (<= (elem-get at (% (!) n)) +double_0) (setq same :nil))) '() a b)
						(and same (> (- b a) (inc +stand_aisle_apart)) (push bad (list a b))))
					(list aisles) 0 (dec (length aisles))))
			(chunk-stands c))
		(assert-list-eq (cat name "'s stands, no seats longer than their most between aisles") '() bad))
	dr_names dr_circuits)

;the land a surface with no hole but the tunnels' mouths: of each chunk
;round a portal of boring, at two levels, no edge open but on the chunk's
;border or along a portal's face within its block's width, none doubled,
;and no triangle facing down, the step cut along a portal's face past the
;mouth closed by a wall of the land
(defq dr_c (circuit-make (rnd-name-seed "boring")) dr_xs (. dr_c :find :xs) dr_zs (. dr_c :find :zs) dr_seen (Fset 11) dr_bad (list)
	dr_faces (chunk-faces dr_c) dr_mouth (+ (chunk-mouth dr_c) +dr_cm)
	;an edge along a portal's face, its cut, within its mouth
	dr_hole (lambda (a b)
		(some (lambda ((fx fz wx wz))
				(every (lambda (p)
						(defq dx (- (first p) fx) dz (- (third p) fz))
						(and (< (abs (- (+ (* dx wx) (* dz wz)) +face_eps)) +dr_cm)
							(< (abs (- (* dz wx) (* dx wz))) dr_mouth)))
					(list a b)))
			dr_faces)))
(each (lambda ((p &ignore))
		(each (lambda (level)
				(defq size (* +chunk_base (n2d (<< 1 level)))
					cx (n2i (floor (/ (elem-get dr_xs p) size))) cz (n2i (floor (/ (elem-get dr_zs p) size))))
				(unless (. dr_seen :find (defq key (str level " " cx " " cz)))
					(. dr_seen :insert key)
					(defq verts (second (chunk-land dr_c level cx cz)) x0 (* (n2d cx) size) z0 (* (n2d cz) size) down 0)
					(bind '(& doubled) (mesh-edges verts +land_floats))
					(times (/ (length verts) (* 3 +land_floats))
						(defq g (mesh-turn verts (!) +land_floats))
						(if (< (second g) (neg (/ (sqrt (nums-dot g g)) +double_10))) (setq down (inc down))))
					(unless (= 0 doubled down (mesh-open-inside verts +land_floats x0 z0 (+ x0 size) (+ z0 size) dr_hole))
						(push dr_bad key))))
			'(0 2)))
	(second (chunk-tunnels dr_c)))
(assert-list-eq "boring's land round its portals, a surface with no hole, none of it facing down" '() dr_bad)

;a touch's blame, of where the other car is from the one steered by its
;wheel: squarely ahead of it, run into, all of +touch_rear; beside it or
;behind it, one; half way round, between
(defun dr-blame (ds dx m)
	(defq me (car-make +dr_ahead +double_0 (floats) +double_1 +double_1) o (car-make (+ +dr_ahead (n2d ds)) (n2d dx) (floats) +double_1 +double_1))
	(elem-set me +car_slope (n2d m))
	(touch-blame me o))
(test-cases
	(dr-blame 5.4 0 0) 3
	(dr-blame 0 1.9 0) 1
	(dr-blame -5.4 0 0) 1
	(dr-blame 2 2 0) 2
	(dr-blame 0 2 1) 2)
