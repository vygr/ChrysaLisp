(report-header "Drive: a circuit of any name, its road and its land")

(import "apps/demos/drive/chunk.inc")
(import "apps/demos/drive/race.inc")
(import "lib/mesh/check.inc")

;one name of each shape there is, each that has taught something, the rest
;being the same path: speedway, a loop with no gravel; boring, a ring of
;five crossings, one over a tunnel, whose every pick once failed, then had a
;kink, then doubled back on itself; gamma, a knot whose tree stood through a
;portal's face; and albert1, that starts on a bank by a bridge
(defq dr_names '("speedway" "boring" "gamma" "albert1")
	dr_circuits (map (# (circuit-make (rnd-name-seed %0))) dr_names))

(defun dr-near (a b tol)
	(<= (abs (- a b)) tol))

(defun dr-wrong (keeps)
	; (dr-wrong keeps) -> names
	;those whose circuit does not keep to a rule
	(filter identity (map (lambda (name c) (if (keeps c) :nil name)) dr_names dr_circuits)))

;the same name, the same circuit, as a child of the farm makes it
(assert-true "a circuit is made the same again"
	(eql (. (last dr_circuits) :find :hs) (. (circuit-make (rnd-name-seed (last dr_names))) :find :hs)))

(assert-list-eq "each closes on itself, its last sample a step from its first" '() (dr-wrong (lambda (c)
	(defq xs (. c :find :xs) zs (. c :find :zs) step (. c :find :step)
		dx (- (first xs) (last xs)) dz (- (first zs) (last zs)))
	(dr-near (sqrt (+ (* dx dx) (* dz dz))) step (* step +double_1/2)))))
(assert-list-eq "each crosses itself as its shape says, a knot once fewer than its lobes, a ring as many" '() (dr-wrong (lambda (c)
	(= (circuit-crossings (. c :find :shape) (. c :find :lobes)) (length (. c :find :crosses))))))
(assert-list-eq "none turns back on itself, boring once did" '() (dr-wrong (lambda (c)
	(curve-smooth? (. c :find :xs) (. c :find :zs) +kink_cos))))

;its height its own, of the seed: never steeper than its grade, no crest
;or dip sharper than +dr_crest, and the road over a crossing clear of the
;road under by +cross_clear, or +stack_clear over a tunnel
(defq +dr_crest (n2d 500) +dr_cm (n2d 0.01) +dr_grade_room (n2d 1.01)
	+dr_off_x (n2d 37) +dr_off_z (n2d 23) +dr_roof (n2d 8.5) +dr_ahead (n2d 100))
(defun dr-bends (c)
	; (dr-bends c) -> (steep sharp)
	;the most its road goes up in a metre, and the most that changes by
	(defq hs (. c :find :hs) n (. c :find :n) step (. c :find :step) steep +double_0 sharp +double_0)
	(times n
		(defq a (elem-get hs (% (+ (!) n -1) n)) b (elem-get hs (!)) d (elem-get hs (% (inc (!)) n)))
		(setq steep (max steep (abs (/ (- d a) (* +double_2 step))))
			sharp (max sharp (abs (/ (- (+ a d) (* +double_2 b)) (* step step))))))
	(list steep sharp))
(assert-list-eq "none is steeper than its grade" '() (dr-wrong (lambda (c)
	(<= (first (dr-bends c)) (* (elem-get (circuit-spec (. c :find :seed)) +circuit_spec_grade) +dr_grade_room)))))
(assert-list-eq "none has a crest or dip too sharp" '() (dr-wrong (lambda (c)
	(<= (second (dr-bends c)) (/ +double_1 +dr_crest)))))
(assert-list-eq "roads clear each other where they cross, more over a tunnel" '() (dr-wrong (lambda (c)
	(defq hs (. c :find :hs))
	(every (lambda ((i j) kind)
			(>= (abs (- (elem-get hs i) (elem-get hs j))) (- (if (eql kind :stack) +stack_clear +cross_clear) +dr_cm)))
		(. c :find :crosses) (. c :find :cross_kinds)))))

;its tunnels and bridges, of the seed, each keeping clear of its
;crossings, its start, its traps and each other, so every meeting of two
;things is one that was made to be, a crossing's bridge and walls
(defun dr-apart (a i0 i1 n)
	;how far sample a is from a run i0 to i1 round a loop of n
	(defq a (% (+ a n n) n) i0 (% (+ i0 n n) n) len (- i1 i0) d (% (+ (- a i0) n n) n))
	(if (<= d len) 0 (min (- d len) (- n d))))
(assert-list-eq "tunnels and bridges keep clear of all else" '() (dr-wrong (lambda (c)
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
	good)))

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
(defq dr_levels '(0 1 2) dr_wheels (lambda (level) (list (car-wheel-verts level +tyre_front) (car-wheel-verts level +tyre_rear))))
(assert-list-eq "a car's body and wheels are right at each level" '()
	(filter (lambda (level) (notevery (const dr-mesh-good) (cat (list (car-body-verts level)) (dr_wheels level)))) dr_levels))
(assert-list-eq "and of no more triangles than they may have, a wheel in front, one behind, a body" '()
	(filter (lambda (level) (some (# (> (/ (length %0) (* 3 +dr_vert +int_size)) %1))
		(push (dr_wheels level) (car-body-verts level)) (elem-get '((1050 1050 6700) (640 640 2400) (300 300 850)) level))) dr_levels))

;each kind of tree, (tree-unit), at each level of detail: a whole number
;of triangles, fewer the further off, but enough far off to be a shape
;with a crown all round, in the cube it is made in
(assert-list-eq "each kind of tree is whole triangles, fewer further off, a shape still, and in its cube" '()
	(filter (lambda (kind)
		(defq counts (map (# (length (tree-unit kind %0))) '(0 1 2)))
		(nand (every (# (= (% %0 (* 3 +tree_unit)) 0)) counts)
			(> (first counts) (second counts) (third counts)) (>= (third counts) (* 12 3 +tree_unit))
			(every (# (< (reduce! (# (max %0 (abs (n2d %1)))) (list %0) +double_0 0 3) +double_1))
				(filter (# (= (elem-get %0 6) +float_0)) (partition (tree-unit kind 0) +tree_unit)))))
		(map! (const !) '() 0 +tree_size)))

;its land, back now, fitted to the track: a chunk at the start holding the
;road there, its land just under the road, a list of each kind of tree; over
;each tunnel, away from its portals, the land over the tube's roof; and
;all round, out of the tunnels and their portals' blocks, the land
;under the road's middle
(assert-list-eq "the chunk at the start holds it, its land just under the road, a list of each kind of tree" '() (dr-wrong (lambda (c)
	(defq s (. c :find :start) x (elem-get (. c :find :xs) s) z (elem-get (. c :find :zs) s)
		h (elem-get (. c :find :hs) s) size +chunk_base under (land-at c x z))
	(bind '((x0 y0 z0 x1 y1 z1) & places) (chunk-land c 0 (n2i (floor (/ x size))) (n2i (floor (/ z size)))))
	(and (<= x0 x x1) (<= z0 z z1) (< y0 h) (< (- h +double_3) y1)
		(= (length places) +tree_size) (< (- h +double_1) under h)))))
(assert-list-eq "the land is over the tunnels' roofs" '() (dr-wrong (lambda (c)
	(bind '(flags &ignore) (chunk-tunnels c))
	(defq n (. c :find :n) good :t)
	(each (lambda (in_tube x z h) (and (= 0 (% (!) 7)) (> in_tube +double_0)
				(> (elem-get flags (% (+ (!) 12) n)) +double_0) (> (elem-get flags (% (+ (!) n -12) n)) +double_0)
				(< (land-at c x z) (+ h +dr_roof))
				(setq good :nil)))
		flags (. c :find :xs) (. c :find :zs) (. c :find :hs))
	good)))
(assert-list-eq "and under the road all round" '() (dr-wrong (lambda (c)
	(bind '(flags &ignore) (chunk-tunnels c))
	(defq n (. c :find :n) hs (. c :find :hs) xs (. c :find :xs) zs (. c :find :zs) good :t)
	(times n (defq i (!))
		(and (= 0 (% i 7))
			(every (# (<= (elem-get flags (% (+ i %0 n) n)) +double_0)) '(-4 0 4))
			(>= (land-at c (elem-get xs i) (elem-get zs i)) (elem-get hs i))
			(setq good :nil)))
	good)))

;its road, every piece, a whole number of vertices, each box holding its
;samples
(assert-list-eq "every piece of road is whole and in its box" '() (dr-wrong (lambda (c)
	(defq pieces (/ (+ (. c :find :n) (dec +road_piece)) +road_piece) good :t)
	(times pieces
		(bind '((x0 y0 z0 x1 y1 z1) mesh) (chunk-road c (!)))
		(defq i (* (!) +road_piece) x (elem-get (. c :find :xs) i) z (elem-get (. c :find :zs) i))
		(unless (and (= 0 (% (length mesh) +road_floats)) (> (length mesh) 0) (<= x0 x x1) (<= z0 z z1))
			(setq good :nil)))
	good)))

;the furniture swept along the track, (chunk-swept), each run of it in a
;piece a closed solid of its own, no edge open or doubled, each triangle
;turned as its normal says: the track's bed, its kerbs and gravel, the
;barriers. And each piece of the road makes its furniture only for its own
;samples, so a run, a block, a column, over the end of one piece is made a
;part by each, never whole by both, and nothing is made twice. Every piece of
;boring, that has all of it
(defq dr_c (second dr_circuits) dr_n (. dr_c :find :n) dr_open (list) dr_over (list))
(times (/ (+ dr_n (dec +road_piece)) +road_piece)
	(defq p (!) s0 (* p +road_piece) s1 (min dr_n (+ s0 +road_piece)))
	(each (lambda ((kit from to))
			(defq verts (solid-verts kit))
			(unless (and (every (const =) '(0 0) (mesh-edges verts +road_floats)) (= (mesh-misturned verts +road_floats) 0))
				(push dr_open p))
			(unless (<= s0 from to s1) (push dr_over (list p from to))))
		(chunk-swept dr_c p)))
(assert-list-eq "every run of swept furniture is a closed solid wound right" '() dr_open)
(assert-list-eq "and is only of its own piece's samples" '() dr_over)

;each stand's aisles at its ends and evenly between, its sections of seats
;no longer than +stand_aisle_apart, so two stands met as one have their
;aisles laid out afresh
(assert-list-eq "no stand has seats longer than their most between aisles" '() (dr-wrong (lambda (c)
	(defq n (. c :find :n) good :t)
	(each (lambda (at)
			(defq aisles (list))
			(each (lambda (f) (if (> f +double_1) (push aisles (!)))) at)
			(each! (lambda (a)
					(defq b (elem-get aisles (inc (!))) same :t)
					;aisles of one stand, seats all the way between
					(each! (lambda () (if (<= (elem-get at (% (!) n)) +double_0) (setq same :nil))) '() a b)
					(and same (> (- b a) (inc +stand_aisle_apart)) (setq good :nil)))
				(list aisles) 0 (dec (length aisles))))
		(chunk-stands c))
	good)))

;the land a surface with no hole but the tunnels' mouths: of each chunk
;round a portal of boring, at two levels, no edge open but on the chunk's
;border or along a portal's face within its block's width, none doubled,
;and no triangle facing down, the step cut along a portal's face past the
;mouth closed by a wall of the land
(defq dr_xs (. dr_c :find :xs) dr_zs (. dr_c :find :zs) dr_seen (Fset 11) dr_bad (list)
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
(assert-list-eq "a touch's blame: ahead, beside, behind, half way, and beside as it is turned" '(3 1 1 2 2)
	(map (# (apply dr-blame %0)) '((5.4 0 0) (0 1.9 0) (-5.4 0 0) (2 2 0) (0 2 1))))
