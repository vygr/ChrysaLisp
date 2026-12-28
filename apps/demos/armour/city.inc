;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour's city, made of the name typed, its seed: a square of blocks,
; +blocks a side, each +block metres, the roads on the lines between them,
; and badlands round it out to the haze.
;
; The plan, (city-plan seed): how many lanes each road has, the lines
; across x and those across z, an avenue every +avenue_every and the
; streets between of two or four, the city's edge a road of two; and each
; block's district, by how far it is from its middle, the core, offices
; and shops, flats, depots and the ruins by the edge, a park or a square
; here and there of the seed.
;
; A name is a kind of place, (city-place): a city of towers; an urban
; quarter of brick, offices and shops round its middle and flats in their
; grounds out to the edge, no towers; a town, low brick round its middle,
; flats, then yards and greens; or a village, a green at its middle, a
; few low brick houses round it and fields beyond, a farm's shed here
; and there. Each its rings of districts, its share of grass in each, how
; far its middle wanders from the square's, how wide its roads, and how
; tall and how much of brick its buildings, (place-sets).
;
; A block holds half of each road round it, so two blocks meet on a
; road's middle line and every edge is the same, its carriageway, then the
; kerb, +kerb high, and the pavement, +pavement wide, then the block's own
; ground. Its corners are a quarter of each junction. A tile is
; +tile_blocks by +tile_blocks blocks, one mesh, (city-tile).
;
; The ground is not quite flat, (city-height): it rises and falls a few
; metres over some hundreds, waves of the seed's, and eases level over the
; last blocks to the city's edge. That is the middle of the road round it,
; whose outer half, its kerb and its pavement are the rim, (city-rim), and
; the badlands begin where that ends, +rim_out. Every face follows it, cut at the same lines across a column of blocks and a row,
; (city-cuts), so the faces either side of an edge meet corner to corner.
;
; A corner is where it is, 1, its normal and its marks, five, the
; shaders' (see ground_lit.shader): its kind; a road then its way along,
; how far across from its middle, how many lanes it has and how far from
; the nearest junction; the rest where it is, x and z, a kerb how high,
; the badlands how far out, and none.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "lib/mesh/solid.inc")
(import "./kinds.inc")

;the city: blocks a side, a block's size, half the city's width, a tile's
;blocks and how many tiles a side; a lane's width, an avenue every so many
;lines, the kerb's height and the pavement's width, and how far from a
;junction its approach is marked
(defq +blocks 10 +block (n2d 128) +city_half (n2d 640) +tile_blocks 5 +tiles 2
	+lane (n2d 3.5) +avenue_every 4 +kerb (n2d 0.15) +pavement +double_4 +approach (n2d 12))

;the rim of the city, outside the middle of the road round it, which has two
;lanes: its kerb, and where its pavement ends and the badlands begin
(defq +rim_kerb (+ +city_half +lane) +rim_out (+ +rim_kerb +pavement))

;the kinds of ground, as a corner has them, ./kinds.inc's
(defq +kind_road (n2d +ground_road) +kind_junction (n2d +ground_junction) +kind_kerb (n2d +ground_kerb) +kind_pave (n2d +ground_pave)
	+kind_plaza (n2d +ground_plaza) +kind_grass (n2d +ground_grass) +kind_yard (n2d +ground_yard) +kind_dirt (n2d +ground_dirt) +kind_bad (n2d +ground_bad))

;the districts, from the middle out
(defq +district_core 0 +district_offices 1 +district_flats 2 +district_depots 3 +district_ruins 4)

;the badlands: out to so far, their grid along a side and out, how far
;out its rows bunch to the city, how high their hills and how deep their
;craters
(defq +bad_far (n2d 7000) +bad_along 64 +bad_out 24 +bad_bunch (n2d 1.8) +bad_hills (n2d 22)
	+bad_crater_deep (n2d 5))

;the ground's waves: how high at most, how far in from the edge they
;are eased from level, how far apart the cuts of a block's faces are at
;most, the step either way its slope is found by, and more than the
;steepest it is: its waves', 0.041, and how steep it is eased, 0.015
(defq +wave_high +double_3 +wave_in (n2d 320) +cut_most (n2d 32) +slope_step +double_1
	+wave_steep (n2d 0.06) +three_tenths (n2d 0.3))

;the kinds of place, and the share of names each is, all those before
;it with it
(defq +place_city 0 +place_urban 1 +place_town 2 +place_village 3
	+place_shares (doubles (n2d 0.35) (n2d 0.6) (n2d 0.85)))

;the records of the city, each a list, its fields by name: a box of a
;building, a mass, (city-masses), from x0 z0 to x1 z1 and from y0 up to
;y1, its kind and its building's number
(enums +box 0
	(enum x0 z0 x1 z1 y0 y1 kind id))
;the plan of a seed, (city-plan)
(enums +plan 0
	(enum lanes_x lanes_z districts grounds waves seed))
;a wall's face, (face-of): where it starts, the way along it, the way out
;and how wide it is
(enums +face 0
	(enum ax az tx tz nx nz wide))
;a box made live, (city-live); a cell of its walls: its kind, how wide
;and high, a shop's, a door's, its middle, its face's turn, and where it
;starts, +cell_at, along its face and up, which bay and storey; and a bay
;square of its floors: its middle, its size, and where it starts
(enums +live 0
	(enum floors perim cells slabs ni nj))
(enums +cell 0
	(enum k part storey shop door mid turn at))
(enums +cell_at 0
	(enum cs0 cy0 ci cj))
(enums +bay 0
	(enum mid dims at))
;a kind of place's numbers, (place-sets)
(enums +sets 0
	(enum core offices flats depots green_core green_offices green_flats green_depots
		spread avenue streets office_least office_more office_brick flats_least flats_more flats_brick))

;module
(env-push)

(defun city-place (seed)
	; (city-place seed) -> num
	;the kind of place of a seed: a city, urban, a town or a village
	(defq r (rnd-hash-unit (rnd-hash seed 117 119)) place +place_city)
	(while (and (< place +place_village) (>= r (elem-get +place_shares place))) (++ place))
	place)

(defun place-sets (place)
	; (place-sets place) -> doubles
	;a kind of place's numbers: how far out, the middle 0 to the edge 1,
	;its core, offices, flats and depots reach, ruins beyond, and always
;the blocks of the square's edge; the share of
	;each's blocks of grass; how far its middle wanders, in blocks; an
	;avenue's lanes and the chance a street has four; its offices' floors
	;at least and more, and their share of brick; its flats' the same
	(case place
		(0 (const (doubles (n2d 0.25) (n2d 0.5) (n2d 0.75) (n2d 0.9) (n2d 0.08) (n2d 0.08) (n2d 0.3) (n2d 0)
			(n2d 1) (n2d 6) (n2d 0.55) (n2d 4) (n2d 8) (n2d 0.5) (n2d 3) (n2d 7) (n2d 0.35))))
		(1 (const (doubles (n2d 0) (n2d 0.2) (n2d 1) (n2d 2) (n2d 0) (n2d 0.1) (n2d 0.35) (n2d 0.1)
			(n2d 2) (n2d 4) (n2d 0.3) (n2d 3) (n2d 3) (n2d 0.85) (n2d 3) (n2d 3) (n2d 0.8))))
		(2 (const (doubles (n2d 0) (n2d 0.3) (n2d 0.6) (n2d 2) (n2d 0) (n2d 0.12) (n2d 0.35) (n2d 0.4)
			(n2d 2.5) (n2d 4) (n2d 0.2) (n2d 2) (n2d 3) (n2d 0.85) (n2d 2) (n2d 3) (n2d 0.7))))
		(:t (const (doubles (n2d 0) (n2d 0.1) (n2d 0.3) (n2d 2) (n2d 0) (n2d 1) (n2d 0.3) (n2d 0.75)
			(n2d 2.5) (n2d 2) (n2d 0) (n2d 2) (n2d 1) (n2d 1) (n2d 2) (n2d 1) (n2d 0.9))))))

(defun city-middle (seed spread)
	; (city-middle seed spread) -> (x z)
	;where a place's middle is, twice in blocks, so the square's middle is
	;+blocks - 1 each way, wandering so far either way
	(defq h (rnd-hash seed 107 109) w (* spread +double_2))
	(list (+ (const (n2d (dec +blocks))) (* w (- (* (rnd-hash-unit h) +double_2) +double_1)))
		(+ (const (n2d (dec +blocks))) (* w (- (* (rnd-hash-unit (rnd-hash-next h)) +double_2) +double_1)))))

(defun city-out (seed spread bi bj)
	; (city-out seed spread bi bj) -> double
	;how far out block bi bj is from the place's middle, the middle 0 and
	;the square's edge from the square's middle 1
	(bind '(mx mz) (city-middle seed spread))
	(/ (max (abs (- (n2d (* bi 2)) mx)) (abs (- (n2d (* bj 2)) mz))) (const (n2d +blocks))))

(defun city-plan (seed)
	; (city-plan seed) -> (lanes_x lanes_z districts grounds waves seed)
	;the lanes of each line across x, then across z, +blocks + 1 each, the
	;edge's of two; each block's district and the kind of its ground, a
	;list of +blocks * +blocks, a row of x a z; the phases of the ground's
	;waves; and the seed
	(defq sets (place-sets (city-place seed)))
	(enum-bind +sets sets core offices flats depots spread avenue streets)
	(defq picks (rnd-picks seed (* 4 (inc +blocks))) avenue (n2i avenue)
		lanes (lambda (k at)
			(cond
				((or (= at 0) (= at +blocks)) 2)
				((= (% at +avenue_every) 0) avenue)
				((< (elem-get picks (+ (* k (inc +blocks)) at)) streets) 4)
				(2)))
		lanes_x (map! (lambda () (lanes 0 (!))) '() 0 (inc +blocks))
		lanes_z (map! (lambda () (lanes 1 (!))) '() 0 (inc +blocks))
		districts (list) grounds (list)
		waves (map (# (* %0 +double_2pi)) (rnd-picks (rnd-hash seed 7 7) 4)))
	(each! (lambda ()
			(defq bi (% (!) +blocks) bj (/ (!) +blocks)
				;how far out from the place's middle, wavering by the seed
				h (rnd-hash seed bi bj) r (rnd-hash-unit h)
				out (max +double_0 (+ (city-out seed spread bi bj) (* (- r +double_1/2) (const (n2d 0.18)))))
				district (cond
					((or (= bi 0) (= bj 0) (= bi (dec +blocks)) (= bj (dec +blocks))) +district_ruins)
					((< out core) +district_core)
					((< out offices) +district_offices)
					((< out flats) +district_flats)
					((< out depots) +district_depots)
					(+district_ruins))
				odd (rnd-hash-unit (rnd-hash-next h)))
			(push districts district)
			(push grounds (cond
				((= district +district_ruins) +kind_dirt)
				((< odd (elem-get sets (+ +sets_green_core district))) +kind_grass)
				((= district +district_depots) +kind_yard)
				((= district +district_flats) +kind_yard)
				(+kind_plaza))))
		'() 0 (* +blocks +blocks))
	(list lanes_x lanes_z districts grounds waves seed))

(defun city-height (plan x z)
	; (city-height plan x z) -> double
	;the ground's height at x z: waves of the plan's, eased level from
	;+wave_in inside the city's edge to it, and 0 outside
	(defq in (/ (- +city_half (max (abs x) (abs z))) +wave_in))
	(cond
		((<= in +double_0) +double_0)
		(:t (bind '(p0 p1 p2 p3) (elem-get plan +plan_waves))
			(defq k0 (const (/ +double_2pi (n2d 900))) k1 (const (/ +double_2pi (n2d 1100)))
				k2 (const (/ +double_2pi (n2d 520))) k3 (const (/ +double_2pi (n2d 330))))
			(defq in (min in +double_1))
			(* +wave_high in in (- +double_3 (* +double_2 in))
				(+ (* (const (n2d 0.55)) (sin (+ (* x k0) p0)) (cos (+ (* z k1) p1)))
					(* +three_tenths (sin (+ (* (+ (* x (const (n2d 0.8))) (* z (const (n2d 0.6)))) k2) p2)))
					(* (const (n2d 0.15)) (cos (+ (* (- (* x (const (n2d 0.6))) (* z (const (n2d 0.8)))) k3) p3))))))))

(defun city-ground (plan x z off)
	; (city-ground plan x z off) -> (place normal)
	;the ground at x z, off above it, and its normal, of its slope a step
	;either way
	(defq hx (- (city-height plan (+ x +slope_step) z) (city-height plan (- x +slope_step) z))
		hz (- (city-height plan x (+ z +slope_step)) (city-height plan x (- z +slope_step))))
	(list (doubles x (+ (city-height plan x z) off) z)
		(vec-norm (doubles (neg hx) (* +double_2 +slope_step) (neg hz)))))

(defun city-block-at (bi bj)
	; (city-block-at bi bj) -> (x z)
	;the least corner of block bi bj
	(list (- (* (n2d bi) +block) +city_half) (- (* (n2d bj) +block) +city_half)))

(defun city-half-road (lanes)
	; (city-half-road lanes) -> double
	;half the width of a road of so many lanes
	(* (n2d lanes) +lane +double_1/2))

(defun city-cuts (lo w e)
	; (city-cuts lo w e) -> (cut ...)
	;the lines across a column of blocks, or a row, from lo, its roads of w
	;and e lanes either side: the road's middle, the kerb, the pavement's
	;inner edge, the end of the junction's approach, and at most every
	;+cut_most; the faces of each block of it cut at all of them in their
	;reach, so they meet those either side corner to corner
	(defq hi (+ lo +block) k1 (+ lo (city-half-road w)) k2 (- hi (city-half-road e)))
	(list lo k1 (+ k1 +pavement) (+ k1 +approach)
		(+ lo (const (n2d 32))) (+ lo (const (n2d 64))) (+ lo (const (n2d 96)))
		(- k2 +approach) (- k2 +pavement) k2 hi))

(defun city-quad (s ps ns ms out)
	; (city-quad s ps ns ms out)
	;a face of four corners in turn round it, each its place, normal and
	;marks, two triangles going round counter clockwise seen from out
	(each (# (solid-put s (elem-get ps %0) (elem-get ns %0) (elem-get ms %0)))
		(if (solid-outward? (first ps) (second ps) (third ps) (elem-get ps 3) out)
			'(0 1 2 0 2 3) '(0 2 1 0 3 2))))

(defun city-drape (s plan xs zs x0 z0 x1 z1 off marks)
	; (city-drape s plan xs zs x0 z0 x1 z1 off marks)
	;a face of the ground from x0 z0 to x1 z1, off above it, cut at the xs
	;and zs within it, each corner marked by (marks x z)
	(defq cx (filter (# (and (>= %0 x0) (<= %0 x1))) xs) cz (filter (# (and (>= %0 z0) (<= %0 z1))) zs)
		nx (length cx) grid (list) up (const (doubles +double_0 +double_1 +double_0)))
	(each (lambda (gz) (each (lambda (gx) (push grid (cat (city-ground plan gx gz off) (list (marks gx gz))))) cx)) cz)
	(each! (lambda ()
			(defq gi (% (!) (dec nx)) gj (/ (!) (dec nx)) at (+ gi (* gj nx))
				corners (map (# (elem-get grid %0)) (list at (inc at) (+ at nx 1) (+ at nx))))
			(city-quad s (map (const first) corners) (map (const second) corners) (map (const third) corners) up))
		'() 0 (* (dec nx) (dec (length cz)))))

(defun city-kerb (s plan cuts along at a0 a1 out)
	; (city-kerb s plan cuts along at a0 a1 out)
	;a kerb's face from the road up to the pavement, along x if along is 0
	;at z at, along z if 1 at x at, from a0 to a1, cut at the cuts within,
	;out the way it faces
	(defq cs (filter (# (and (>= %0 a0) (<= %0 a1))) cuts)
		low (map (# (first (if (= along 0) (city-ground plan %0 at +double_0) (city-ground plan at %0 +double_0)))) cs))
	(each (lambda (l0 l1)
			(defq t0 (nums-add l0 (const (doubles +double_0 +kerb +double_0))) t1 (nums-add l1 (const (doubles +double_0 +kerb +double_0))))
			(city-quad s (list t0 t1 l1 l0) (list out out out out)
				(list (doubles +kind_kerb (first t0) (third t0) +kerb +double_0) (doubles +kind_kerb (first t1) (third t1) +kerb +double_0)
					(doubles +kind_kerb (first l1) (third l1) +double_0 +double_0) (doubles +kind_kerb (first l0) (third l0) +double_0 +double_0))
				out))
		low (slice low 1 -1)))

(defun city-block (s plan bi bj)
	; (city-block s plan bi bj)
	;block bi bj into the solid s: half of each road round it, its
	;junctions' quarters, its kerbs, its pavement and its own ground, all
	;on the ground's waves
	(enum-bind +plan plan lanes_x lanes_z grounds)
	(bind '(x0 z0) (city-block-at bi bj))
	(defq x3 (+ x0 +block) z3 (+ z0 +block)
		lw (elem-get lanes_x bi) le (elem-get lanes_x (inc bi))
		ln (elem-get lanes_z bj) ls (elem-get lanes_z (inc bj))
		;the kerb's line, and the pavement's inner edge
		x1 (+ x0 (city-half-road lw)) x2 (- x3 (city-half-road le))
		z1 (+ z0 (city-half-road ln)) z2 (- z3 (city-half-road ls))
		px1 (+ x1 +pavement) px2 (- x2 +pavement) pz1 (+ z1 +pavement) pz2 (- z2 +pavement)
		xs (city-cuts x0 lw le) zs (city-cuts z0 ln ls)
		ground (elem-get grounds (+ bi (* bj +blocks))) kind +kind_junction)
	;a corner's marks, of its kind, where it is
	(defq marks (lambda (x z) (doubles kind x z +double_0 +double_0)))
	;the junctions' quarters
	(each (lambda ((a0 c0 a1 c1)) (city-drape s plan xs zs a0 c0 a1 c1 +double_0 marks))
		(list (list x0 z0 x1 z1) (list x2 z0 x3 z1) (list x0 z2 x1 z3) (list x2 z2 x3 z3)))
	;the roads' halves, west and east along z, north and south along x,
	;each corner marked its way along, across from the middle, the lanes
	;and how far from the nearest junction
	(defq along 1 mid x0 lanes lw r0 z1 r1 z2)
	(defq road-marks (lambda (x z)
		(defq a (if (= along 0) x z))
		(doubles +kind_road a (- (if (= along 0) z x) mid) (n2d lanes) (min (- a r0) (- r1 a)))))
	(city-drape s plan xs zs x0 z1 x1 z2 +double_0 road-marks)
	(setq mid x3 lanes le)
	(city-drape s plan xs zs x2 z1 x3 z2 +double_0 road-marks)
	(setq along 0 mid z0 lanes ln r0 x1 r1 x2)
	(city-drape s plan xs zs x1 z0 x2 z1 +double_0 road-marks)
	(setq mid z3 lanes ls)
	(city-drape s plan xs zs x1 z2 x2 z3 +double_0 road-marks)
	;the kerbs, each facing its road
	(city-kerb s plan zs 1 x1 z1 z2 (const (doubles +double_-1 +double_0 +double_0)))
	(city-kerb s plan zs 1 x2 z1 z2 (const (doubles +double_1 +double_0 +double_0)))
	(city-kerb s plan xs 0 z1 x1 x2 (const (doubles +double_0 +double_0 +double_-1)))
	(city-kerb s plan xs 0 z2 x1 x2 (const (doubles +double_0 +double_0 +double_1)))
	;the pavement round, its four sides each to the corners
	(setq kind +kind_pave)
	(city-drape s plan xs zs x1 z1 x2 pz1 +kerb marks)
	(city-drape s plan xs zs x1 pz2 x2 z2 +kerb marks)
	(city-drape s plan xs zs x1 pz1 px1 pz2 +kerb marks)
	(city-drape s plan xs zs px2 pz1 x2 pz2 +kerb marks)
	;the block's own ground
	(setq kind ground)
	(city-drape s plan xs zs px1 pz1 px2 pz2 +kerb marks))

(defun city-tile (plan tile)
	; (city-tile plan tile) -> floats
	;a tile by its number, its blocks, +tile_blocks a side, the corners of
	;their triangles
	(defq s (solid-make) ti (% tile +tiles) tj (/ tile +tiles))
	(each! (lambda ()
			(city-block s plan (+ (* ti +tile_blocks) (% (!) +tile_blocks)) (+ (* tj +tile_blocks) (/ (!) +tile_blocks))))
		'() 0 (* +tile_blocks +tile_blocks))
	(nums-convert (solid-verts s) (floats)))

(defun city-tile-box (tile)
	; (city-tile-box tile) -> (lo hi)
	;the box a tile is in, from the lowest the ground goes up to its
	;pavement where it is highest
	(defq size (const (* +block (n2d +tile_blocks))))
	(bind '(x z) (city-block-at (* (% tile +tiles) +tile_blocks) (* (/ tile +tiles) +tile_blocks)))
	(list (doubles x (neg +wave_high) z) (doubles (+ x size) (+ +wave_high +kerb) (+ z size))))

(defun city-bad-height (seed x z out)
	; (city-bad-height seed x z out) -> double
	;the badlands' height at x z, so far out of the city, 0 at its edge:
	;low hills of the seed's, eased in from the edge, and its craters
	(bind '(a b c d e f) (rnd-picks seed 6))
	(defq ease (min +double_1 (* out (const (n2d 12))))
		hills (* +bad_hills ease (+ (* (sin (+ (* x (const (n2d 0.0011))) (* a +double_2pi))) (cos (+ (* z (const (n2d 0.0013))) (* b +double_2pi))))
			(* +double_1/2 (sin (+ (* (+ x z) (const (n2d 0.0031))) (* c +double_2pi))))
			(* +double_1/4 (cos (+ (* (- x z) (const (n2d 0.0057))) (* d +double_2pi)))))))
	;the craters, each a bowl with a lip, of hashes of their cell
	(defq cell (const (n2d 600)) ci (n2i (floor (/ x cell))) cj (n2i (floor (/ z cell)))
		h (rnd-hash seed ci cj) cx (* (+ (n2d ci) (rnd-hash-unit h)) cell)
		h (rnd-hash-next h) cz (* (+ (n2d cj) (rnd-hash-unit h)) cell)
		h (rnd-hash-next h) cr (+ (const (n2d 20)) (* (const (n2d 60)) (rnd-hash-unit h)))
		dx (- x cx) dz (- z cz) r (/ (sqrt (+ (* dx dx) (* dz dz))) cr))
	(+ hills (* ease +bad_crater_deep (cond
		((< r +double_1) (- (* r r) +double_1))
		((< r +double_2) (* +three_tenths (sin (* (- r +double_1) +double_pi))))
		(+double_0)))))

(defun city-rim (s plan)
	; (city-rim s plan)
	;the rim into the solid s: the outer half of the road round the city, a
	;junction's where a road meets it, then its kerb and its pavement and
	;the drop from that to the badlands, cut as the blocks inside are; and
	;the four corners
	(bind '(lanes_x lanes_z &ignore) plan)
	(defq kind :nil marks (lambda (x z) (doubles kind x z +double_0 +double_0))
		way (lambda (along out) (if (= along 0) (doubles +double_0 +double_0 out) (doubles out +double_0 +double_0))))
	(each (lambda ((along side))
			(defq lines (if (= along 0) lanes_x lanes_z) mid (* side +city_half) lanes 2
				across (map (# (* side %0)) (if (> side +double_0) (list +city_half +rim_kerb +rim_out) (list +rim_out +rim_kerb +city_half)))
				;a face from a0 to a1 along it, and from c0 to c1 out
				strip (lambda (a0 a1 c0 c1 rise mark)
					(defq lo (min (* side c0) (* side c1)) hi (max (* side c0) (* side c1)))
					(if (= along 0) (city-drape s plan cuts across a0 lo a1 hi rise mark)
						(city-drape s plan across cuts lo a0 hi a1 rise mark)))
				road-marks (lambda (x z)
					(defq a (if (= along 0) x z))
					(doubles +kind_road a (- (if (= along 0) z x) mid) (n2d lanes) (min (- a r0) (- r1 a)))))
			(each! (lambda (w e)
					(defq b0 (first (city-block-at (!) 0)) b1 (+ b0 +block)
						cuts (city-cuts b0 w e) r0 (+ b0 (city-half-road w)) r1 (- b1 (city-half-road e)))
					(setq kind +kind_junction)
					(strip b0 r0 +city_half +rim_kerb +double_0 marks)
					(strip r1 b1 +city_half +rim_kerb +double_0 marks)
					(strip r0 r1 +city_half +rim_kerb +double_0 road-marks)
					(setq kind +kind_pave)
					(strip b0 b1 +rim_kerb +rim_out +kerb marks)
					(city-kerb s plan cuts along (* side +rim_kerb) b0 b1 (way along (neg side)))
					(city-kerb s plan cuts along (* side +rim_out) b0 b1 (way along side)))
				(list lines (rest lines)) 0 +blocks))
		(list (list 0 +double_-1) (list 0 +double_1) (list 1 +double_-1) (list 1 +double_1)))
	;a corner: the junction's quarter outside, the pavement round it, its
	;kerb in, and the drop out
	(each (lambda ((sx sz))
			(defq in_x (* sx +city_half) kerb_x (* sx +rim_kerb) out_x (* sx +rim_out)
				in_z (* sz +city_half) kerb_z (* sz +rim_kerb) out_z (* sz +rim_out)
				span (# (list (min %0 %1) (max %0 %1)))
				patch (lambda (xa za xb zb rise)
					(bind '(x0 x1) (span xa xb)) (bind '(z0 z1) (span za zb))
					(city-drape s plan (list x0 x1) (list z0 z1) x0 z0 x1 z1 rise marks))
				edge (lambda (along at a b out)
					(bind '(lo hi) (span a b))
					(city-kerb s plan (list lo hi) along at lo hi (way along out))))
			(setq kind +kind_junction)
			(patch in_x in_z kerb_x kerb_z +double_0)
			(setq kind +kind_pave)
			(patch kerb_x in_z out_x kerb_z +kerb)
			(patch in_x kerb_z out_x out_z +kerb)
			(edge 1 kerb_x in_z kerb_z (neg sx)) (edge 0 kerb_z in_x kerb_x (neg sz))
			(edge 1 out_x in_z out_z sx) (edge 0 out_z in_x out_x sz))
		(list (list +double_-1 +double_-1) (list +double_1 +double_-1) (list +double_-1 +double_1) (list +double_1 +double_1))))

(defun city-badlands (plan)
	; (city-badlands plan) -> floats
	;the rim of the city, (city-rim), and the badlands round it, four
	;sides each a grid from the rim's edge out to +bad_far, its rows bunched to the edge, each side's ends
	;its neighbours', so they meet; each corner's normal of the heights
	;either side of it
	(defq seed (elem-get plan +plan_seed) rim (solid-make) out (cap (* 4 +bad_along +bad_out 72) (doubles))
		half_at (# (+ +rim_out (* (const (- +bad_far +rim_out)) (pow %0 +bad_bunch))))
		at (lambda (side s r)
			(defq hh (half_at r) a (* s hh))
			(case side
				(0 (list a (neg hh)))
				(1 (list hh a))
				(2 (list (neg a) hh))
				(:t (list (neg hh) (neg a)))))
		place (lambda (side s r)
			(bind '(x z) (at side s r))
			(doubles x (city-bad-height seed x z r) z))
		put (lambda (p n r)
			(push out (first p) (second p) (third p) +double_1 (first n) (second n) (third n) +kind_bad (first p) (third p) r +double_0))
		step +double_4)
	(each! (lambda ()
			(defq side (% (!) 4) k (/ (!) 4) ia (% k +bad_along) ir (/ k +bad_along)
				s0 (- (/ (* +double_2 (n2d ia)) (const (n2d +bad_along))) +double_1) s1 (- (/ (* +double_2 (n2d (inc ia))) (const (n2d +bad_along))) +double_1)
				r0 (/ (n2d ir) (const (n2d +bad_out))) r1 (/ (n2d (inc ir)) (const (n2d +bad_out)))
				corners (map (lambda ((s r))
						(defq p (place side s r))
						;the normal of the heights a step either way
						(defq hx (- (city-bad-height seed (+ (first p) step) (third p) r) (city-bad-height seed (- (first p) step) (third p) r))
							hz (- (city-bad-height seed (first p) (+ (third p) step) r) (city-bad-height seed (first p) (- (third p) step) r)))
						(list p (vec-norm (doubles (neg hx) (* +double_2 step) (neg hz))) r))
					(list (list s0 r0) (list s1 r0) (list s1 r1) (list s0 r1))))
			;two triangles, each going round counter clockwise seen from above
			(each (lambda ((i j k))
					(bind '(a b c) (map (# (elem-get corners %0)) (list i j k)))
					(each (lambda ((p n r)) (put p n r))
						(if (> (second (vec-cross-3d (nums-sub (first b) (first a)) (nums-sub (first c) (first a)))) +double_0)
							(list a b c) (list a c b))))
				'((0 1 2) (0 2 3))))
		'() 0 (* 4 +bad_along +bad_out))
	(city-rim rim plan)
	(nums-convert (cat (solid-verts rim) out) (floats)))

;module
(export-symbols '(city-place place-sets city-out city-plan city-height city-ground city-block-at city-half-road city-cuts city-quad city-tile city-tile-box city-bad-height city-badlands))
(env-pop)
