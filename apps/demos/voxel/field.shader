;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the worlds: is a place in what is solid, below 0, and what is a
; voxel there of. All of a world is the same a cube on, any way it does
; not end, +vox_ends, as it is made of waves and things that fit the cube. A place is given in voxels,
; and what a world is made by has steps of its own, +vox_fine voxels each.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./names.inc")

;voxels to a step of what a world is made by, how many steps the cube is
;each way, and once round it
(defconst fine (float +vox_fine) world (/ (float +vox_side) fine)
	round "6.283185307179586" turn (/ round world)
	;how far off a thing is that there is none of
	nowhere 1000.0)

;a number for a square of so many, the same a cube on, 0 to 1, by what it is
;asked for: each key has a lattice of its own
(defun chance-at :float (:vec2 at :float many :int key)
	(lattice2 (+ (mod at many) (* many (float key)))))

;how far from a ball, a ring lying flat, and a post, their middles at 0
(defun ball :float (:vec3 p :float r)
	(- (length p) r))

(defun ring :float (:vec3 p :float r thick)
	(- (length (vec2 (- (length (:xz p)) r) (:y p))) thick))

(defun post :float (:vec2 p :float r)
	(- (length p) r))

;a place from the middle of the nearest of those so far apart
(defun near-one :vec3 (:vec3 p :float apart)
	(* (- (fract (/ p apart)) 0.5) apart))

;how high the ground rolls, -1 to 1 or so
(defun roll :float (:vec2 at)
	(+ (* 0.5 (sin (+ (* 2.0 (:x at)) (* 1.3 (sin (:y at))))))
		(* 0.35 (sin (+ (* 3.0 (:y at)) (* 1.1 (cos (* 2.0 (:x at)))))))
		(* 0.15 (sin (+ (* 7.0 (:x at)) (* 5.0 (:y at)))))))

;a layer of land in the air, its top at high, thickest where it rolls up
(defun isle :float (:vec3 p :float high way)
	(defq at (* (:xz p) turn)
		m (roll (+ at (vec2 way (* 1.7 way))))
		top (+ high (* 9.0 (sin (* 5.0 (+ (:x at) way)))  (sin (* 4.0 (:y at)))) (* 14.0 m))
		foot (- top (* 150.0 (max 0.0 (- m 0.1)) (+ 0.8 (* 0.2 (sin (* 23.0 (:x at))) (sin (* 19.0 (:y at))))))))
	(max (- (:y p) top) (- foot (:y p))))

;rings and balls hung about, how big round and how thick a ring is, more
;than a block or how it leans is lost, ./leans.shader
(defconst hoop 22.0 hoop_thick 3.5 hoop_ball 7.0)

(defun set-of :float (:float d :vec3 q)
	(min d (min (ring (:xzy q) hoop hoop_thick) (ball q hoop_ball))))

;the two islands, one over the other and each its own shape, and a place by
;the ring and ball nearest to it
(defun islands :float (:vec3 p)
	(min (isle p 150.0 0.0) (isle p 390.0 2.1)))

(defun by-ring :vec3 (:vec3 p)
	(near-one (+ p (vec3 40.0 20.0 90.0)) 128.0))

(defun isles :float (:vec3 p)
	(set-of (islands p) (by-ring p)))

(defun caves :float (:vec3 p)
	(defq a (* p turn 3.0) b (* p turn 11.0)
		g (+ (* (sin (:x a)) (cos (:y a))) (* (sin (:y a)) (cos (:z a))) (* (sin (:z a)) (cos (:x a))))
		h (+ (* (sin (:x b)) (cos (:y b))) (* (sin (:y b)) (cos (:z b))) (* (sin (:z b)) (cos (:x b)))))
	;more room than rock, and shafts down through it all, for the sun
	(max (* 26.0 (- 0.8 g (* 0.1 h))) (- (post (- (* (fract (/ (:xz p) 256.0)) 256.0) 128.0) 40.0))))

;the city, its walls, floors, windows and roofs on the lines of the cells, 4
;steps apart; what is not, the pavement, how deep a window is set in, a mast
;or a post, is in a cell with one more colour at most. A plot
;is how wide, with a tower in the middle of it and a street all round, whose
;ground is how high, and the pavement on that
(defconst plot (float +vox_plot) plots (/ world plot) cell_line (/ (float +vox_cell) fine) ground (float +vox_ground) pave 9.0 pave_half 24.0
	;how high a floor is, of brick and of the rest, how deep a window is set in,
	;and how many floors a tower has before it goes in as it goes up
	brick_floor (float +vox_brick_floor) slab_floor (float +vox_slab_floor) reveal 2.0
	floors_brick 15.5 floors_steps 20.5 floors_mast 36.5
	;how many of the low ones are of brick, and of the high ones of concrete
	brick_share 0.75 slab_share 0.45
	;how thick a mast is, and how high
	mast 2.0 mast_high 48.0
	;a bridge from tower to tower: how wide each side, and how high, how high
	;the lower tower is at least, and how many there are of those there may be
	bridge_half 4.0 bridge_high 12.0 bridge_least 110.0 bridge_share 0.6
	;how long a dash of a road's line is, and a band of a mast, and the half of
	;that line's width
	dash 8.0 line_half 1.0
	;a street lamp's post: where on the pavement each way from the middle of a
	;plot, how thick each side, and how high
	lamp_out 22.0 lamp_wide 1.0 lamp_high 32.0)

;a place of the world as the city has it, half a plot over, so the middle of
;a room of lamps is a crossing
(defun city-at :vec3 (:vec3 p)
	(+ p (vec3 (* 0.5 plot) 0.0 (* 0.5 plot))))

;what the city asks chance for
(enums +city 0
	(enum floors kind width bridge bridge_high))

;what a tower is built of
(enums +wall 0
	(enum brick concrete glass))

;what a tower is of, by the two last of what is said of it, (tower-of), and
;how high a floor of it is
(defun wall-of :int (:vec4 of)
	(if (< (:w of) floors_brick) (if (< (:z of) brick_share) +wall_brick +wall_concrete) (if (< (:z of) slab_share) +wall_concrete +wall_glass)))

(defun floor-of :float (:vec4 of)
	(if (= (wall-of of) +wall_brick) brick_floor slab_floor))

;the tower of a plot: how wide each side it is, how high, a chance of its
;own, and how many floors it has
(defun tower-of :vec4 (:vec2 at)
	(defq floors (+ 5.0 (floor (* 46.0 (pow (chance-at at plots +city_floors) 1.5)))) pick (chance-at at plots +city_kind))
	(vec4 (+ 12.0 (* cell_line (floor (* 2.99 (chance-at at plots +city_width)))))
		;a coping over its floors, all round its roof
		(+ ground cell_line (* floors (floor-of (vec4 0.0 0.0 pick floors)))) pick floors))

;how high it goes in a cell each side, the first time and the second: over
;the wall at the foot of a floor, which is the ledge's coping
(defun steps-of :vec2 (:vec4 of)
	(if (< (:w of) floors_steps) (vec2 (:y of)) (+ ground cell_line (* slab_floor (floor (* (:w of) (vec2 0.55 0.8)))))))

;how wide each side it is at a height
(defun half-at :float (:vec4 of :float y)
	(defq high (steps-of of))
	(- (:x of) (* cell_line (+ (if (< (:x high) y) 1.0 0.0) (if (< (:y high) y) 1.0 0.0)))))

;is there a pool on the roof of a tower, and is there a mast
(defun pooled :bool (:vec4 of)
	(and (< (fract (* (:z of) 7.0)) 0.45) (< (:w of) floors_mast)))

(defun masted :bool (:vec4 of)
	(> (:w of) floors_mast))

;which window of its floor a place on a wall is at, from the corner, 0 where
;there is none: one and one of brick, two and one of concrete, and all glass
(defun window-at :float (:vec3 in :vec4 of)
	(defq half (half-at of (:y in)) along (min (abs (:x in)) (abs (:z in))) from_corner (floor (/ (- half along) cell_line)) wall (wall-of of)
		apart (if (= wall +wall_brick) 2.0 3.0))
	(cond
		((or (< (:y in) ground) (> (:y in) (- (:y of) cell_line)) (< (mod (- (:y in) ground) (floor-of of)) cell_line) (< from_corner 1.0)) 0.0)
		((= wall +wall_glass) (+ 1.0 (floor (/ from_corner 2.0))))
		((< (mod from_corner apart) 1.0) 0.0)
		(:t (+ 1.0 (floor (/ from_corner apart))))))

;the bridge over the street a place is nearest, from a tower to the next: how
;high its floor is, 0 where there is none
(defun bridge-of :float (:vec2 at)
	(defq one (tower-of at) two (tower-of (+ at (vec2 1.0 0.0))) low (min (:y one) (:y two)))
	(if (or (< low bridge_least) (> (chance-at at plots +city_bridge) bridge_share)) 0.0
		(+ ground (* slab_floor (floor (* (/ low slab_floor) (+ 0.35 (* 0.35 (chance-at at plots +city_bridge_high)))))))))

(defun bridge-at :vec2 (:vec3 p)
	(vec2 (floor (- (/ (:x p) plot) 0.5)) (floor (/ (:z p) plot))))

(defun bridge :float (:vec3 p)
	(defq at (bridge-at p) high (bridge-of at))
	(if (< high 1.0) (return plot))
	(max (- (abs (- (:z p) (* (+ (:y at) 0.5) plot))) bridge_half) (- (abs (- (:y p) high (* 0.5 bridge_high))) (* 0.5 bridge_high))))

;is a place of it in its glass, the cell between its floor and its roof
(defun bridge-glass :bool (:vec3 p)
	(defq up (- (:y p) (bridge-of (bridge-at p))))
	(and (> up cell_line) (< up (* 2.0 cell_line))))

;a place from the middle of its plot
(defun in-plot :vec3 (:vec3 p)
	(defq in (- (:xz p) (* (+ (floor (/ (:xz p) plot)) 0.5) plot)))
	(vec3 (:x in) (:y p) (:y in)))

;a tower, and its roof cut out of it within the coping
(defun tower :float (:vec3 in :vec4 of)
	(defq off (max (abs (:x in)) (abs (:z in))) y (:y in) high (steps-of of) top (- (half-at of (:y of)) cell_line)
		d (min (max (- off (:x of)) (- y (:x high))) (min (max (- off (- (:x of) cell_line)) (- y (:y high))) (max (- off (half-at of (:y of))) (- y (:y of))))))
	(if (and (/= (wall-of of) +wall_glass) (> (window-at in of) 0.5)) (setq d (max d (- (+ off reveal) (half-at of y)))))
	(max d (min (- top off) (- y (- (:y of) cell_line)))))

;a street lamp's post, and the cap over its lantern, two cells up from that:
;off is how far from the middle of it a place is, the more of the two ways
(defun lamp-post :float (:float off y)
	(defq over (+ lamp_high (* 2.0 cell_line)))
	(min (max (- off lamp_wide) (- y lamp_high)) (max (- off (* 0.5 cell_line)) (max (- over y) (- y over lamp_wide)))))

(defun towers :float (:vec3 p)
	(defq of (tower-of (floor (/ (:xz p) plot))) in (in-plot p) off (max (abs (:x in)) (abs (:z in))) y (:y p) d (min (tower in of) (bridge p)))
	(if (pooled of) (setq d (min d (max (- off (- (half-at of (:y of)) cell_line)) (- y (- (:y of) reveal))))))
	(if (masted of) (setq d (min d (max (- off mast) (- y (:y of) mast_high)))))
	;the lamp's, at the one corner, on the pavement
	(setq d (min d (lamp-post (max (abs (- (:x in) lamp_out)) (abs (- (:z in) lamp_out))) y)))
	(min d (min (- y ground) (max (- off pave_half) (- y pave)))))

;what a voxel of it is of
(defun tower-stuff :int (:vec3 p)
	(defq at (floor (/ (:xz p) plot)) of (tower-of at) in (in-plot p) off (max (abs (:x in)) (abs (:z in))) y (:y p) half (half-at of y) wall (wall-of of) pick (:z of)
		along (min (abs (:x in)) (abs (:z in))))
	(cond
		;the road, a line down the middle of it, and the pavement
		((< y ground) (if (and (> off (- (* 0.5 plot) line_half)) (< along pave_half) (< (mod (+ along cell_line) (* 2.0 dash)) dash)) +vox_mat_road_paint +vox_mat_tarmac))
		((and (> off half) (< y pave)) +vox_mat_concrete)
		((and (> (min (:x in) (:z in)) (- lamp_out 2.0)) (< y (+ lamp_high (* 3.0 cell_line)))) +vox_mat_dark)
		;the mast, in bands
		((and (masted of) (< off mast) (> y (- (:y of) cell_line))) (if (< (mod y (* 2.0 dash)) dash) +vox_mat_red +vox_mat_white))
		;a bridge, glass over its floor and under its roof
		((or (> off half) (> y (:y of))) (if (bridge-glass p) +vox_mat_window +vox_mat_concrete_pale))
		;the roof: the coping, what is in it, and what that is on
		((and (> y (- (:y of) cell_line)) (> off (- half cell_line))) +vox_mat_concrete_pale)
		((> y (- (:y of) cell_line)) +vox_mat_water)
		((and (> y (- (:y of) (* 2.0 cell_line))) (< off (- half cell_line))) (if (pooled of) +vox_mat_white +vox_mat_concrete))
		;the windows, some of them lit, a whole one each
		((and (> off (- half cell_line)) (> (window-at in of) 0.5))
			;by which wall it is in, and which half of that, but for the one in
			;the middle, that is in both
			(defq which (window-at in of) across_x (> (abs (:x in)) (abs (:z in)))
				middle (= which (window-at (if across_x (vec3 (:xy in) 0.0) (vec3 0.0 (:yz in))) of))
				side (+ (if across_x 1.0 0.0) (if (> (if across_x (:x in) (:z in)) 0.0) 2.0 0.0) (if (and (not middle) (> (if across_x (:z in) (:x in)) 0.0)) 4.0 0.0)))
			(if (< (lattice3 (vec3 (+ side (* 8.0 which)) (floor (/ (- y ground) (floor-of of))) (+ (:x at) (* plots (:y at))))) 0.2) +vox_mat_window_lit +vox_mat_window))
		((= wall +wall_glass) (if (< (fract (* pick 11.0)) 0.5) +vox_mat_clad_dark +vox_mat_clad_pale))
		((= wall +wall_concrete) (if (< (fract (* pick 5.0)) 0.5) +vox_mat_concrete +vox_mat_concrete_pale))
		((< pick 0.4) +vox_mat_brick_red)
		((< pick 0.6) +vox_mat_brick_buff)
		(:t +vox_mat_brick_brown)))

;noise smooth from 0 to 1 through space, of a lattice of so many a cube,
;the same a cube on
(defun lump :float (:vec3 p :float many)
	(defq q (* p (/ many world)) i (floor q) f (fract q) a (mod i many) b (mod (+ i 1.0) many))
	(setq f (* f f (- 3.0 (* 2.0 f))))
	(mix
		(mix (mix (lattice3 a) (lattice3 (vec3 (:x b) (:yz a))) (:x f))
			(mix (lattice3 (vec3 (:x a) (:y b) (:z a))) (lattice3 (vec3 (:xy b) (:z a))) (:x f)) (:y f))
		(mix (mix (lattice3 (vec3 (:xy a) (:z b))) (lattice3 (vec3 (:x b) (:y a) (:z b))) (:x f))
			(mix (lattice3 (vec3 (:x a) (:yz b))) (lattice3 b) (:x f)) (:y f))
		(:z f)))

;lumps of rock hung in space
(defun lumps :float (:vec3 p)
	(- 0.62 (+ (* 0.7 (lump p 7.0)) (* 0.2 (lump p 17.0)) (* 0.07 (lump p 40.0)) (* 0.03 (lump p 90.0)))))

;how ragged a thing is, 0 to 1 a voxel
(defun ragged :float (:vec3 p)
	(lattice3 (mod (floor (* p fine)) (float +vox_side))))

;a box, half as big as size each way
(defun crate :float (:vec3 p size)
	(defq q (- (abs p) size))
	(+ (length (max q 0.0)) (min (max (:x q) (max (:y q) (:z q))) 0.0)))

;one and another melted together, k voxels about where they meet
(defun melt :float (:float a b k)
	(defq h (clamp (+ 0.5 (/ (* 0.5 (- b a)) k)) 0.0 1.0))
	(- (mix b a h) (* k h (- 1.0 h))))

;how far apart they are, steps, and how many there are each way
(defconst shape_apart 128.0 shapes_across (/ world shape_apart))

;which shape is in each eighth of a half of the cube, a +vox_shape
(defun shape-kind :int (:vec3 p)
	(int (min (* (lattice3 (mod (floor (/ p shape_apart)) shapes_across)) (float +vox_shape_size)) (- (float +vox_shape_size) 1.0))))

;the shapes that fields are tried with, one to each, some on their side
(defun shapes :float (:vec3 p)
	(defq kind (shape-kind p) q (near-one p shape_apart) s (if (> (lattice3 (mod (+ (floor (/ p shape_apart)) 7.0) shapes_across)) 0.5) (:xzy q) q))
	(cond
		((= kind +vox_shape_ball) (ball s 34.0))
		((= kind +vox_shape_ring) (ring s 32.0 11.0))
		((= kind +vox_shape_cube) (crate s (vec3 28.0)))
		((= kind +vox_shape_cut) (max (crate s (vec3 30.0)) (- (ball s 38.0))))
		(:t (melt (ball (- s (vec3 0.0 14.0 0.0)) 22.0) (ring (+ s (vec3 0.0 14.0 0.0)) 30.0 9.0) 16.0))))

;halls round wells that are open to the sky, three storeys of them, and over
;their roof domes, and a tower between each four wells: how wide a bay is and how high a storey, where its
;vault springs from and how wide that is, how far apart
;the wells are and how far round one is, how high a floor is, and the roof
(defconst bay 64.0 wells (* 4.0 bay) storey 128.0 spring 74.0 arch 27.0 well 52.0 floor_high 8.0 roof 392.0 rail_high 21.0 posts 24.0
	;how wide a tile of the floor is, and how far from a well's edge the
	;middles of the plain ones are
	tile 8.0 kerb 12.0
	;the domes: how high their middles are, how big, how thick, and the eye
	;in the top of one
	dome_high 384.0 dome 25.0 dome_thick 3.0 dome_eye 7.0
	;the towers: how thick they are and their foot, how high their balcony
	;is, the floor and the top of the room over it that their light is in, and
	;how many posts are round that, the middle of the ball on them and how big
	;that is, and their tip
	tower_wide 10.0 tower_foot 14.0 balcony 452.0 lantern_low 456.0 lantern_high 468.0 lantern_posts 6.0 cap_high 482.0 cap 14.0 tip 505.0
	;a band round one, and how far the parapet of a well goes
	band_high 422.0 parapet 4.0)

;where a place is from the middle of the nearest well, flat, and how far
(defun by-well :vec2 (:vec2 at)
	(- (mod at wells) (* 0.5 wells)))

(defun from-well :float (:vec2 at)
	(length (by-well at)))

;how far round a middle a place is from the nearest of so many posts:
;what is thinner than two blocks is lost between them, so they are few and stout
(defun to-post :float (:vec2 at :float around many)
	(* (- 0.5 (abs (- (fract (/ (* (atan2 (:y at) (:x at)) many) round)) 0.5))) (/ (* around round) many)))

;is the bay of a place a whole one, clear of a well
(defun whole-bay :bool (:vec2 at)
	(> (from-well (* (+ (floor (/ at bay)) 0.5) bay)) 80.0))

;how far a place is from the middle of the pillar nearest to it
(defun pillar :float (:vec3 p)
	(length (:xz (near-one (+ p (* 0.5 bay)) bay))))

;where a place is from the middle of the nearest tower, flat, and a tower
(defun by-tower :vec2 (:vec2 at)
	(by-well (+ at (* 0.5 wells))))

(defun hall-tower :float (:vec2 at :float y)
	(defq off (length at)
		;what it stands on, and its balcony
		d (min (min (max (- off tower_wide) (- y lantern_low)) (max (- off tower_foot) (- y roof floor_high))) (- (length (vec2 (- off tower_wide 2.0) (- y balcony))) 3.0))
		;its light, in a ring of posts, and what they hold up
		light_off (min (- off 3.0) (- (length (vec2 (- off 8.0) (to-post at off lantern_posts))) 2.0)))
	(setq d (min d (min (max light_off (max (- lantern_low y) (- y lantern_high))) (max (- off 11.5) (- (abs (- y lantern_high 2.0)) 2.0)))))
	(min d (min (max (- (length (vec2 off (- y cap_high))) cap) (- lantern_high y))
		(min (max (- off 2.2 (* 0.2 (- tip y))) (max (- y tip) (- cap_high y))) (- (length (vec2 off (- y tip))) 3.6)))))

(defun halls :float (:vec3 p)
	(defq h (mod (:y p) storey) q (near-one p bay) around (from-well (:xz p)) up (max 0.0 (- h spring))
		;the vault, two barrels across each other, and pillars that spread to it
		d (max (- spring h) (- arch (min (length (vec2 (:x q) up)) (length (vec2 (:z q) up)))))
		wide (+ 4.5 (* 4.0 (ease (- spring 18.0) (+ spring 6.0) h)) (* 1.5 (- 1.0 (ease floor_high (+ floor_high 5.0) h)))))
	(setq d (min d (min (- h floor_high) (max (- (pillar p) wide) (- h (+ spring 12.0))))))
	;the wells go down to a pool, with a rim round each and a rail above
	(setq d (min (max d (min (- well around) (- (:y p) 3.0))) (- (length (vec2 (- around well) (- h floor_high))) 3.0)))
	(if (> (:y p) storey)
		(setq d (min d (min (- (length (vec2 (- around well) (- h rail_high))) 2.4)
			(max (- (length (vec2 (- around well) (to-post (by-well (:xz p)) around posts))) 2.2) (max (- h rail_high) (- floor_high h)))))))
	(setq d (max d (- (:y p) (if (< around (+ well parapet)) (+ dome_high rail_high 3.0) roof))))
	;a dome over each whole bay, and the way up into it
	(if (> (:y p) (- roof floor_high)) (setq d (min d (hall-tower (by-tower (:xz p)) (:y p)))))
	(when (and (whole-bay (:xz p)) (> (:y p) (- dome_high (- storey spring))))
		(defq flat_off (length (:xz q)) out (- (length (vec3 (:x q) (- (:y p) dome_high) (:z q))) dome))
		(setq d (min (max d (- (- dome 4.0) flat_off)) (max (max (max out (- (- out) dome_thick)) (- dome_high (:y p))) (- dome_eye flat_off)))))
	d)

;what a voxel of the halls is of
(defun hall-of :int (:vec3 p)
	;each storey has two stones for its floor and one for its pillars
	(defq tile_dark 0 tile_light 0 shaft 0)
	(cond
		((< (:y p) storey) (setq tile_dark +vox_mat_marble tile_light +vox_mat_stone_white shaft +vox_mat_stone_sand))
		((< (:y p) (* 2.0 storey)) (setq tile_dark +vox_mat_stone_green tile_light +vox_mat_stone_cream shaft +vox_mat_stone_rose))
		(:t (setq tile_dark +vox_mat_stone_blue tile_light +vox_mat_stone_white shaft +vox_mat_stone_white)))
	(defq h (mod (:y p) storey) q (abs (near-one p bay)) around (from-well (:xz p)) post_off (pillar p))
	(cond
		((and (< (:y p) 4.0) (< around well)) +vox_mat_water)
		;a tower, by how high: its foot and a band, its balcony, the light in
		;its posts, and its ball and tip
		((and (> (:y p) roof) (< (length (by-tower (:xz p))) (+ tower_foot 4.0)))
			(cond
				((or (< (:y p) (+ roof floor_high)) (> (:y p) (+ cap_high cap)) (< (abs (- (:y p) balcony)) 4.0)) +vox_mat_gold)
				((or (< (abs (- (:y p) band_high)) 2.0) (< (abs (- (:y p) lantern_high 2.0)) 2.0)) +vox_mat_gold)
				((> (:y p) lantern_high) +vox_mat_copper)
				((and (> (:y p) lantern_low) (< (length (by-tower (:xz p))) 5.0)) +vox_mat_lit)
				(:t +vox_mat_stone_white)))
		((> (:y p) roof) (if (< around (+ well parapet)) +vox_mat_gold
			(if (> (length (vec3 (:x q) (- (:y p) dome_high) (:z q))) (- dome 1.0)) +vox_mat_copper +vox_mat_plaster)))
		;a well's rim and rail, from where the floor is up, as a circle of it on
		;the floor would be of steps, and down the well a cell
		((and (< (abs (- around well 1.0)) 4.0) (< h (+ rail_high 3.0)) (or (> h floor_high) (and (> h (- floor_high 4.0)) (< around (+ well 2.0))))) +vox_mat_gold)
		;the floor, in chequers, and a line round each bay, whole tiles by a
		;well plain, and all of the roof
		((< h floor_high) (cond
			((> (:y p) dome_high) +vox_mat_plaster)
			((< (from-well (* (+ (floor (/ (:xz p) tile)) 0.5) tile)) (+ well kerb)) tile_light)
			((> (max (:x q) (:z q)) (- (* 0.5 bay) 1.0)) +vox_mat_gold)
			((< (mod (+ (floor (/ (:x p) tile)) (floor (/ (:z p) tile))) 2.0) 0.5) tile_dark)
			(:t tile_light)))
		((and (< post_off 9.0) (< h (+ spring 2.0)))
			(if (or (< h (+ floor_high 4.0)) (and (> h (- spring 10.0)) (< h (- spring 7.0)))) +vox_mat_gold shaft))
		;the vault, its ribs where the barrels meet
		((< (abs (- (:x q) (:z q))) 1.5) +vox_mat_gold)
		(:t +vox_mat_plaster)))

;a station in space, all there is of its world, its middle at hub. It is of
;two decks, one far under the other, each a ring that is walked in, square,
;with windows all along it and four spokes to its middle: a garden under a
;dome of glass over a hall of plants, with a well down through both to a
;hangar that is open to space. A tower at each corner joins the rings, a
;lookout on it, and over that a mast with its wings. All of it that is flat is
;square to the cube and in whole cells, so it is as sharp as a voxel is. How
;far out a ring is, how far the lower is under the other, how far under the
;middle of its ring a floor is, the dome's size and how high its middle is,
;and how far apart the ribs are, a window between each two
(defconst hub (vec3 256.0 288.0 256.0) ring_out 208.0 decks 128.0 deck 16.0 glass_out 75.0 glass_low 8.0 ribs 64.0
	;how far a rib is to each side, and a window
	rib_half 4.0 pane_half 20.0
	;half of the room in a ring, flat and up, how high its arches are, and how
	;far out its walls are and its ribs
	ring_room 16.0 arch_high 12.0 ring_wall 20.0 ring_rib 24.0
	;the well: half its room and how far out its wall is; the pool round it in
	;the garden, how far out that is and its rim, and how high a rim is
	well_room 12.0 well_wall 16.0 pool_out 28.0 pool_rim 32.0 rim_top -12.0
	;the posts by it that lanterns are on: where, each way, how thick to each
	;side, and how high their tops are
	pool_post 30.0 pool_post_half 2.0 pool_post_high -8.0
	;what the dome stands in: a collar, how far out its middle is and how
	;thick it is each side of that; and round each spoke that comes in, a
	;frame, how far out it is from and to, and how wide each side and high
	;of the garden: half as wide as its paths, and how low the first step under
	;its floor goes
	path_half 8.0 skirt_low -36.0
	collar_out 77.0 collar_half 5.0 frame_from 64.0 frame_to 84.0 frame_half 20.0 frame_high 16.0
	;the middle of a deck, how far out its room is and its wall, and how high
	;the hall's ceiling is
	mid_room 80.0 mid_wall 84.0 hall_top 16.0
	;a tower: how high the room of its lookout is, from where and to where, how
	;far under the lower deck it goes, and how high its mast is
	look_low 28.0 look_top 56.0 tower_low -184.0 mast_top 200.0
	;its roof, the step on that, half as thick as the mast, and half as high as
	;its room between the decks
	roof_top (+ look_top 8.0) step_top (+ roof_top 8.0) mast_half 4.0 between_half 36.0
	;a spoke, how far under a deck its middle is, half of its room, its walls
	;and its ribs
	spoke_under 4.0 spoke_room 12.0 spoke_wall 16.0 spoke_rib 20.0
	;a wing: how far in from its mast it begins and ends, and how high
	wing_from 8.0 wing_to 80.0 wing_low 88.0 wing_top 184.0
	;the hangar: half its room, along and across, its floor and its ceiling,
	;how thick its walls are, and how far along the middle of a pad is
	hangar_long 120.0 hangar_wide 56.0 hangar_floor -232.0 hangar_top -176.0 hangar_wall 4.0 pad_at 72.0)

;how far a place is, along a line, from the nearest of what is so far apart
(defun beat :float (:float a every)
	(* (- (fract (+ (/ a every) 0.5)) 0.5) every))

;how far outside a box, flat, half as big as size each way
(defun plate :float (:vec2 q size)
	(defq d (- (abs q) size))
	(+ (length (max d 0.0)) (min (max (:x d) (:y d)) 0.0)))

;a window of the ring, flat along its wall, below 0 in it: none where a
;spoke comes in, nor round the inside of a corner. And one of a spoke
(defun ring-window :float (:vec2 tube :float run)
	(max (max (- (abs (- (:y tube) 2.0)) 10.0) (- (abs (beat run ribs)) pane_half))
		(if (> (:x tube) 0.0) (- run 214.0) (max (- run 150.0) (- 24.0 run)))))

(defun spoke-window :float (:float y out)
	(max (- (abs (+ y 2.0)) 6.0) (- (abs (- out 128.0)) pane_half)))

;where a place is from the middle of the nearest tower, flat, out from it all
;ways, and by its lookout, half as high as wide, and between the decks
(defun by-corner :vec2 (:vec3 q)
	(- (abs (:xz q)) ring_out))

(defun corner-window :float (:vec2 c :float y)
	(max (- (min (abs (:x c)) (abs (:y c))) 8.0) (min (max (- (+ look_low 4.0) y) (- y (- look_top 4.0))) (- (abs (+ y (* 0.5 decks))) 24.0))))

;the wings on its mast, one each way in from it, thin and flat
(defun wing :float (:vec2 c :float y)
	(max (max (- wing_low y) (- y wing_top)) (max (- (max (abs (:x c)) (abs (:y c))) wing_to)
		(max (max (max (:x c) (:y c)) (- wing_from (max (abs (:x c)) (abs (:y c))))) (- (min (abs (:x c)) (abs (:y c))) 2.0)))))

;a place on the deck that it is by, from the middle of that
(defun on-deck :vec3 (:vec3 q)
	(vec3 (:x q) (if (< (:y q) (* -0.5 decks)) (+ (:y q) decks) (:y q)) (:z q)))

;what stands on a deck's floor, as high as a rim is, below 0 at its heights
(defun on-floor :float (:float y)
	(max (- (- deck) y) (- y rim_top)))

;the boxes along a ring's middle that shrubs grow in, one between each two
;ribs: how far out of one a place is, flat, and one
(defun boxes :float (:vec2 tube :float run)
	(max (- (abs (:x tube)) 4.0) (max (- (abs (beat run ribs)) 12.0) (max (- 40.0 run) (- run 150.0)))))

(defun hedge :float (:vec2 tube :float run)
	(max (boxes tube run) (on-floor (:y tube))))

;the beds of the hall, three rows in each quarter of it: out of a row, flat
(defun bed :float (:vec3 q)
	(defq at (abs (:xz q)))
	(max (- (abs (- (mod (- (:x at) pool_out) 16.0) 4.0)) 4.0) (max (- pool_out (min (:x at) (:y at))) (- (max (:x at) (:y at)) 68.0))))

;a window of the hall, two in each wall, clear of the spokes
(defun hall-window :float (:float y run)
	(max (- (abs (- run 44.0)) pane_half) (- (abs y) 8.0)))

;the panes that are flat, in the middle of their walls
(defun flat-glass :float (:vec3 q)
	(defq e (on-deck q) out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) tube (vec2 (- out ring_out) (:y e))
		c (by-corner q) off (max (abs (:x c)) (abs (:y c))))
	(min (min (max (- (abs (- (abs (:x tube)) (* 0.5 (+ ring_room ring_wall)))) 1.0) (ring-window tube run)) (max (- (abs (- run (* 0.5 (+ spoke_room spoke_wall)))) 1.0) (spoke-window (:y e) out)))
		(min (max (- (abs (- off (* 0.5 (+ ring_room ring_wall)))) 1.0) (corner-window c (:y q)))
			(if (= (:y e) (:y q)) nowhere (max (- (abs (- out (* 0.5 (+ mid_room mid_wall)))) 1.0) (hall-window (:y e) run))))))

;how far out of the frames of the spokes a place is, below 0 in one; and what
;the dome and its collar are cut by there: they go a little into a frame, so
;what is seen of them is not the end of them
(defun by-frame :float (:float run y)
	(max (- run frame_half) (- y frame_high)))

(defun cut-frame :float (:vec3 q)
	(- -2.0 (by-frame (min (abs (:x q)) (abs (:z q))) (:y q))))

;the dome's glass, clear of the outside of what holds it, none of it in the
;spokes
(defun dome-glass :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) in (- (length (+ q (vec3 0.0 glass_low 0.0))) glass_out 5.0))
	(max (max (- (abs in) 1.0) (- (- glass_low) (:y q))) (cut-frame q)))

;a shuttle on each pad of the hangar, from its middle, its nose out: what is
;flat of it, its wings, its fins and what it stands on, and its hull
(defun by-ship :vec3 (:vec3 q)
	(vec3 (- (abs (:x q)) pad_at) (- (:y q) hangar_floor 12.0) (abs (:z q))))

(defun ship-flat :float (:vec3 s)
	(min (max (max (- (abs (+ (:y s) 2.0)) 2.0) (- (abs (+ (:x s) 8.0)) 16.0)) (- (:z s) (- 20.0 (* 0.8 (:x s)))))
		(min (max (- (abs (- (:z s) 18.0)) 2.0) (max (- (abs (+ (:x s) 18.0)) 6.0) (- (abs (- (:y s) 8.0)) 8.0)))
			(max (- (abs (- (:z s) 6.0)) 2.0) (max (- (abs (:x s)) 16.0) (- (abs (+ (:y s) 8.0)) 4.0))))))

(defun ship-hull :float (:vec3 s)
	(defq nose (max 0.0 (- (:x s) 8.0)))
	(min (- (length (vec3 (* (max 0.0 (- (abs (+ (:x s) 6.0)) 14.0)) (if (> (:x s) 0.0) 0.5 1.0)) (:y s) (:z s))) (- 8.5 (* 0.1 nose)))
		(max (- (length (vec2 (- (:y s) 3.0) (- (:z s) 9.0))) 4.0) (max (- -28.0 (:x s)) (+ (:x s) 10.0)))))

;what is flat of the station
(defun station-flat :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) h (:y q) e (on-deck q) y (:y e) around (length (:xz q)) lower (/= y h)
		;its ring, by how far it is over its middle, a spoke, and a corner
		tube (vec2 (- out ring_out) y) spoke (vec2 run (+ y spoke_under)) wall (abs (:x tube)) c (by-corner q) off (max (abs (:x c)) (abs (:y c)))
		rib (- (abs (beat (- run (* 0.5 ribs)) ribs)) rib_half) spoke_ribs (- (abs (beat (- out (* 0.5 ribs)) ribs)) rib_half)
		shell (min (min (plate tube (vec2 ring_wall)) (max (plate tube (vec2 ring_rib)) rib))
			(max (min (plate spoke (vec2 spoke_wall)) (max (plate spoke (vec2 spoke_rib)) spoke_ribs)) (max (- 64.0 out) (- out 190.0))))
		;the room in it all: the ring's, but for its arches, and the spokes'
		archway (max rib (- (max (- wall 12.0) (- y arch_high))))
		room (min (max (plate tube (vec2 ring_room)) (- archway)) (max (plate spoke (vec2 spoke_room)) (max (- 56.0 out) (- out 196.0)))))
	;the middle of the deck, the hall's or the garden's, up through its roof
	;under the dome
	(setq shell (min shell (max (- out mid_wall) (if lower (- (abs y) 24.0) (- (abs (+ y 16.0)) 8.0))))
		room (min room (max (- (- deck) y) (if lower (max (- out mid_room) (- y hall_top)) (min (max (- out mid_room) (+ y 12.0)) (- around 73.0))))))
	;a frame round each spoke for the dome to meet
	(if (not lower) (setq shell (min shell (max (by-frame run y) (max (- (abs (+ y spoke_under)) frame_half) (max (- frame_from out) (- out frame_to)))))))
	;the well's wall, down to the hangar's roof, which hangs by it, with what is
	;stepped under the garden, and the towers
	(setq shell (min shell (min (max (- out (if (> h skirt_low) 56.0 (if (> h -48.0) 36.0 well_wall))) (max (- (+ hangar_top (* 2.0 hangar_wall)) h) (+ h deck 4.0)))
			(max (- off ring_rib) (max (- tower_low h) (- h roof_top)))))
		room (min room (min (max (- off well_room) (max (- (- 0.0 decks deck) h) (- h look_top)))
			(max (- off ring_room) (min (max (- look_low h) (- h look_top)) (- (abs (+ h (* 0.5 decks))) between_half))))))
	;the hangar, that is open at its ends
	(setq shell (min shell (max (plate (vec2 (:z q) (- h (* 0.5 (+ hangar_floor hangar_top)))) (vec2 (+ hangar_wide hangar_wall) (+ (* 0.5 (- hangar_top hangar_floor)) (* 2.0 hangar_wall)))) (- (abs (:x q)) hangar_long)))
		room (min room (max (- (abs (:z q)) hangar_wide) (max (- hangar_floor h) (- h hangar_top)))))
	;the windows, and the well down through it all
	(setq room (min room (min (max (ring-window tube run) (max (- 14.0 wall) (- wall 26.0))) (max (spoke-window y out) (max (- 10.0 run) (- run 22.0)))))
		room (min room (min (max (corner-window c h) (max (- 14.0 off) (- off 26.0))) (max (- out well_room) (max (- (- hangar_top 4.0) h) (- h rim_top))))))
	(if lower (setq room (min room (max (hall-window y run) (max (- 78.0 out) (- out 86.0))))))
	(defq d (min (max shell (- room)) (min (flat-glass q) (hedge tube run))))
	;a rim round the well, one round the pool, and the posts by it
	(setq d (min d (max (min (max (- out well_wall) (- well_room out)) (if lower nowhere (max (- out pool_rim) (- pool_out out)))) (on-floor y))))
	(if (not lower) (setq d (min d (max (plate (- (abs (:xz q)) pool_post) (vec2 pool_post_half)) (max (- (- deck) y) (- y pool_post_high))))))
	;the beds of the hall
	(if lower (setq d (min d (max (bed q) (on-floor y)))))
	;what is on a tower: a step, its mast and the wings of that, and what
	;stands in the hangar
	(setq d (min d (min (max (- off 16.0) (max (- roof_top h) (- h step_top))) (min (max (- off mast_half) (max (- roof_top h) (- h mast_top))) (wing c h)))))
	(min d (ship-flat (by-ship q))))

;the collar, round over the deck and straight down through it to the floor
(defun collar :float (:vec3 q)
	(max (max (- (length (vec2 (- (length (:xz q)) collar_out) (max 0.0 (+ (:y q) glass_low)))) collar_half) (- (- deck) (:y q)))
		(cut-frame q)))

;how far round it a place is, 0 to 1
(defun around-at :float (:vec3 q)
	(+ (/ (atan2 (:z q) (:x q)) round) 0.5))

;the garden's trees, round its pool: how many, how far out, how high and
;thick a trunk is; the clumps of leaves of a crown, how many, how many of them
;are low, on a limb each, how far out and high those are, and how big one is;
;how thick a limb is; how ragged leaves are, in lumps and by the voxel;
;and how far from wood they are of one colour, a cell from corner to corner
(defconst trees 8.0 trees_out 48.0 trunk_high 25.0 trunk_wide 2.3 clumps 8 limbs 5 clump_out 9.0 clump_high 24.0 clump 7.5 limb_wide 1.4
	leaf_lumps 3.0 leaf_edge 4.0 leaf_plain 7.0)

;a place from the foot of the tree nearest to it, out, up and round, and which
;one that is
(defun tree-at :vec4 (:vec3 q)
	(defq on (* (around-at q) trees) turned (* (- (fract on) 0.5) (/ round trees)) out (length (:xz q)))
	(vec4 (- (* out (cos turned)) trees_out) (+ (:y q) deck) (* out (sin turned)) (mod (floor on) trees)))

;the middle of a trunk at a height, which is not straight, and of a clump
(defun trunk-at :vec3 (:float y which)
	(vec3 (* 1.6 (- (sin (+ (* 0.13 y) which)) (sin which))) y (* 1.6 (- (cos (+ (* 0.11 y) which)) (cos which)))))

(defun clump-at :vec3 (:int n :float which)
	(defq i (float n) a (+ (* 2.4 i) (* 1.7 which)))
	(+ (trunk-at trunk_high which) (if (< n limbs)
		(vec3 (* clump_out (cos a)) (+ (- clump_high trunk_high) (* 3.0 (sin (+ which (* 2.1 i))))) (* clump_out (sin a)))
		(vec3 (* 4.0 (cos a)) (+ 4.0 (* 1.5 (- i (float limbs)))) (* 4.0 (sin a))))))

;how far from a line from one place to another
(defun line-off :float (:vec3 p a b)
	(defq along (- b a) from (- p a))
	(length (- from (* along (clamp (/ (dot from along) (dot along along)) 0.0 1.0)))))

;a tree's wood: its trunk, with roots, and a limb to each low clump
(defun wood :float (:vec4 t)
	(defq p (:xyz t) which (:w t) y (:y p) off (- p (trunk-at y which)) flat (length (:xz off))
		root (* (exp (* -0.35 (max y 0.0))) (+ 1.6 (cos (+ which (* 5.0 (atan2 (:z off) (:x off)))))))
		d (max (- flat trunk_wide root (* -0.03 y)) (- y trunk_high)))
	(for (n 0 limbs)
		(setq d (min d (- (line-off p (trunk-at (+ 11.0 (* 1.5 (float n))) which) (clump-at n which)) limb_wide))))
	d)

;its leaves, by where it is in the world too, for how ragged they are
(defun leaves :float (:vec4 t :vec3 q)
	(defq d nowhere)
	(for (n 0 clumps)
		(setq d (min d (- (length (* (- (:xyz t) (clump-at n (:w t))) (vec3 1.0 1.35 1.0))) clump))))
	;only near them is it asked how they are
	(if (> d (+ leaf_lumps leaf_edge)) (return d))
	(+ d (* leaf_lumps 2.0 (- (lump (+ q hub) 96.0) 0.5)) (* leaf_edge (- (ragged (+ q hub)) 0.5))))

;the grass of the garden, a blade a voxel, up from its floor
(defun lawn :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))))
	(max (max (- pool_rim out) (- path_half run)) (max (max (- (length (:xz q)) (- collar_out collar_half)) (- (- 0.0 deck 2.0) (:y q))) (- (:y q) (- (* 1.8 (ragged (+ (vec3 (:x q) 0.0 (:z q)) hub))) deck)))))

;what holds the dome's glass: tubes up it and round it, the last a cap, and
;how many go up it, and round it were it a whole ball, once round that
(defconst dome_ribs 16.0 dome_rings 20.0)

(defun dome-frame :float (:vec3 q)
	(defq out (length (:xz q)) up (+ (:y q) glass_low) in (- (length (vec2 out up)) glass_out)
		to_rib (* (- (abs (- (fract (* (around-at q) dome_ribs)) 0.5)) 0.5) out (/ round dome_ribs))
		to_ring (* (- (abs (- (fract (* (atan2 up out) (/ dome_rings round))) 0.5)) 0.5) glass_out (/ round dome_rings))
		run (min (abs (:x q)) (abs (:z q))))
	(max (max (min (- (min (length (vec2 to_rib in)) (length (vec2 to_ring in))) 2.6) (max (- (abs in) 2.6) (- out 14.0))) (- up))
		(cut-frame q)))

;the engines under the hangar, four bells of them, from the nearest: hollow,
;with what burns up in it
(defun by-engine :vec3 (:vec3 q)
	(vec3 (- (abs (:x q)) 72.0) (- (:y q) hangar_floor) (- (abs (:z q)) 28.0)))

(defun engine :float (:vec3 n)
	(defq wide (+ 9.0 (* 0.25 (- -8.0 (:y n)))) off (length (:xz n)))
	(max (max (- off wide) (- (- wide 3.5) off)) (max (- -46.0 (:y n)) (+ (:y n) 8.0))))

(defun burning :float (:vec3 n)
	(max (- (length (:xz n)) (+ 7.0 (* 0.25 (- -8.0 (:y n))))) (max (- -18.0 (:y n)) (+ (:y n) 8.0))))

;what is round of it: the dome and its collar, its trees' wood, the engines, and the hulls
;of the shuttles
(defun station-round :float (:vec3 q)
	(defq n (by-engine q))
	(min (min (min (collar q) (min (dome-frame q) (dome-glass q))) (max (wood (tree-at q)) (- (+ (:y q) deck 1.0))))
		(min (min (engine n) (burning n)) (ship-hull (by-ship q)))))

;what grows in the beds of the hall, higher here and there
(defun crop :float (:vec3 q)
	(defq y (+ (:y q) decks) at (+ q hub))
	(max (max (bed q) (+ rim_top (* -1.0 y))) (- y rim_top 2.0 (* 14.0 (max 0.0 (- (lump (vec3 (:x at) 0.0 (:z at)) 64.0) 0.3))) (* 3.0 (ragged at)))))

;what grows in the boxes of the rings, a little over their sides
(defun shrub :float (:vec3 q)
	(defq e (on-deck q) out (max (abs (:x q)) (abs (:z q))) d (boxes (vec2 (- out ring_out) 0.0) (min (abs (:x q)) (abs (:z q)))) y (:y e) at (+ q hub))
	;only near one is it asked how it is
	(if (> (max d (abs (+ y 6.0))) 10.0) (return 10.0))
	(max (max (+ d 1.0 (* -2.5 (ragged at))) (- rim_top y)) (- y rim_top 3.0 (* 7.0 (lump (vec3 (:x at) 0.0 (:z at)) 64.0)) (* 2.5 (ragged (+ at 9.0))))))

;what grows in it, a voxel here and there, and not smooth
(defun station-green :float (:vec3 q)
	(min (min (leaves (tree-at q) q) (lawn q)) (min (crop q) (shrub q))))

(defun station :float (:vec3 p)
	(defq q (- p hub))
	(min (station-green q) (min (station-flat q) (station-round q))))

;is a leaf, or a blade, one of the pale ones, picked voxel by voxel
(defconst pale_share 0.4)

(defun pale-leaf :bool (:vec3 p)
	(< (ragged (+ p 5.0)) pale_share))

;what a voxel of the station is of
(defun station-of :int (:vec3 p)
	(defq q (- p hub) out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) h (:y q) e (on-deck q) y (:y e) around (length (:xz q))
		lower (/= y h) tube (vec2 (- out ring_out) y) wall (abs (:x tube)) tree (tree-at q) c (by-corner q) off (max (abs (:x c)) (abs (:y c)))
		s (by-ship q) n (by-engine q))
	(cond
		;on a tower: its wings, glass in a frame, and its mast, in bands
		((and (> h look_top) (> around mid_room)) (cond
			((and (< off mast_half) (> h step_top)) (if (< (mod h 16.0) 8.0) +vox_mat_red +vox_mat_white))
			((< (wing c h) 0.0) (if (or (< (mod (- h wing_low) 20.0) 4.0) (< (mod (- off wing_from) 20.0) 4.0)) +vox_mat_gold +vox_mat_glass))
			(:t +vox_mat_panel_dark)))
		;the hangar: its engines, its shuttles, and its floor and what is on it
		((< h (+ hangar_top (* 2.0 hangar_wall))) (cond
			((< h (- hangar_floor (* 2.0 hangar_wall))) (cond ((< (burning n) 0.5) +vox_mat_thrust) ((< (engine n) 0.5) +vox_mat_copper) (:t +vox_mat_panel_dark)))
			((and (> off 24.0) (< (ship-hull s) 0.5)) (cond
				((and (> (:x s) 8.0) (> (:y s) 2.0) (< (:x s) 18.0)) +vox_mat_glass)
				((< (:x s) -22.0) +vox_mat_dark)
				((and (< (:x s) -8.0) (> (:x s) -12.0)) +vox_mat_red)
				(:t +vox_mat_white)))
			((and (> off 24.0) (< (ship-flat s) 0.0)) (if (< (:y s) -4.0) +vox_mat_dark (if (> (:z s) 28.0) +vox_mat_red +vox_mat_white)))
			((and (> (abs (:x q)) (- hangar_long 8.0)) (< (abs (:z q)) (+ hangar_wide hangar_wall)))
				(if (< (mod (+ (:z q) h) 16.0) 8.0) +vox_mat_yellow +vox_mat_dark))
			((and (< h hangar_floor) (< (abs (:z q)) hangar_wide))
				(if (and (< (plate (vec2 (- (abs (:x q)) pad_at) (:z q)) (vec2 32.0)) 0.0) (> (max (abs (- (abs (:x q)) pad_at)) (abs (:z q))) 28.0)) +vox_mat_yellow +vox_mat_panel))
			((and (> h hangar_top) (< h (+ hangar_top 4.0)) (< (abs (:z q)) 4.0) (> out well_wall)) +vox_mat_lit)
			(:t +vox_mat_panel)))
		((and (not lower) (or (< (dome-frame q) 0.6) (and (> out frame_from) (< out frame_to) (< (by-frame run y) 0.0) (> y (- 0.0 spoke_under frame_half))))) +vox_mat_panel_dark)
		;the collar, but where it is in the deck, seen from over that
		((and (not lower) (< (collar q) 0.6) (or (> y (- glass_low)) (< around collar_out))) +vox_mat_panel_dark)
		((< (min (flat-glass q) (if lower nowhere (dome-glass q))) 0.25) +vox_mat_pane)
		;the well, a line of light down each side of it
		((and (< out well_wall) (or (< y (- deck)) (and lower (> y hall_top)))) (if (and (< run 2.0) (< out (+ well_room 2.0))) +vox_mat_lit +vox_mat_panel))
		;the hall: its beds, its floor, and the lights over them
		((and lower (< out mid_room)) (cond
			((< (crop q) 0.0) (if (pale-leaf p) +vox_mat_leaf_pale +vox_mat_leaf))
			((and (> y (- deck)) (< y rim_top)) +vox_mat_white)
			((> y hall_top) (if (and (< (bed q) 0.0) (< y (+ hall_top 4.0))) +vox_mat_lit +vox_mat_panel))
			((< y (- deck)) (if (or (< run path_half) (< out 24.0)) +vox_mat_panel_dark +vox_mat_panel))
			(:t +vox_mat_panel_dark)))
		;the garden
		((and (not lower) (or (< around (- collar_out collar_half -1.0)) (and (< out mid_room) (< y (- deck)))))
			;what is green is of two, and by wood or the collar of the one, so no
			;cell has three
			(defq wood_off (wood tree) two (and (> wood_off leaf_plain) (< around (- collar_out collar_half leaf_plain))) pale (and two (pale-leaf p)))
			(cond
				((< h (- 0.0 deck 4.0)) (if (< h skirt_low) +vox_mat_panel_dark +vox_mat_panel))
				((and (< out pool_out) (< y (- deck))) +vox_mat_water)
				((and (< out pool_rim) (> y (- deck)) (< y pool_post_high)) (if (< y rim_top) +vox_mat_white +vox_mat_panel_dark))
				;every other tree is in blossom, and the more of the pale the higher
				((< (leaves tree q) 0.0)
					(setq pale (and two (> (* (- (:y tree) 14.0) "0.05") (ragged (+ p 5.0)))))
					(if (> (mod (:w tree) 2.0) 0.5) (if pale +vox_mat_blossom_pale +vox_mat_blossom) (if pale +vox_mat_leaf_pale +vox_mat_leaf)))
				((and (> y (- deck)) (< wood_off 1.0) (> (:y tree) 1.5)) +vox_mat_bark)
				((> y (- deck)) (if pale +vox_mat_leaf_pale +vox_mat_leaf))
				((or (< run path_half) (< out pool_rim)) +vox_mat_plaster)
				(:t (if pale +vox_mat_leaf_pale +vox_mat_leaf))))
		;a tower between the decks and in its lookout: a line of light at the
		;top of each room, round its windows, and its floors
		((and (< off ring_rib) (or (> h ring_rib) (and (< h (- ring_rib)) (> h (- ring_rib decks))) (< h (- 0.0 decks ring_rib)))) (cond
			((and (> off ring_room) (< off ring_wall) (or (and (> h (- look_top 4.0)) (< h look_top)) (and (< h (- between_half (* 0.5 decks))) (> h (- between_half (* 0.5 decks) 4.0))))) +vox_mat_lit)
			((< (corner-window c h) 4.0) +vox_mat_panel_dark)
			(:t +vox_mat_panel)))
		;in the ring: the boxes, the floor, a line of light over it, and
		;in each arch, and in each corner, a plate that a lamp is set in
		((< (shrub q) 0.0) (if (pale-leaf p) +vox_mat_leaf_pale +vox_mat_leaf))
		((< (hedge tube run) 0.0) +vox_mat_white)
		((and (< y (- deck)) (< wall ring_room)) (if (< wall 8.0) +vox_mat_panel_dark +vox_mat_panel))
		((and (> y arch_high) (< wall 4.0)) (if (or (< y ring_room) (> run (- ring_out ring_rib))) +vox_mat_panel_dark +vox_mat_lit))
		;round each window, and the ribs outside
		((and (> wall ring_room) (< wall ring_wall) (< (ring-window tube run) 4.0)) +vox_mat_panel_dark)
		((and lower (< out mid_wall) (< (hall-window y run) 4.0)) +vox_mat_panel_dark)
		((and (> out 180.0) (> (plate tube (vec2 ring_wall)) 0.0)) +vox_mat_panel_dark)
		((and (< out 180.0) (> out mid_wall) (or (< (spoke-window y out) 4.0) (> (plate (vec2 run (+ y spoke_under)) (vec2 spoke_wall)) 0.0))) +vox_mat_panel_dark)
		(:t +vox_mat_panel)))

(defun field :float (:vec3 at :int scene)
	(defq p (/ at fine))
	(* fine (cond
		((= scene +vox_scene_isles) (isles p))
		((= scene +vox_scene_caves) (caves p))
		((= scene +vox_scene_towers) (towers (city-at p)))
		((= scene +vox_scene_noise) (lumps p))
		((= scene +vox_scene_halls) (halls p))
		((= scene +vox_scene_station) (station p))
		(:t (shapes p)))))

;what a voxel is of, its middle there
(defun matter :int (:vec3 at :int scene)
	(defq p (/ at fine))
	(cond
		((= scene +vox_scene_isles)
			(defq q (by-ring p) deep (vec3 0.0 (* 6.0 (ragged p)) 0.0))
			(cond
				((< (ball q hoop_ball) 0.5) +vox_mat_gold)
				((< (ring (:xzy q) hoop hoop_thick) 0.5)
					;striped round
					(if (< (fract (* (atan2 (:y q) (:x q)) 1.5915)) 0.5) +vox_mat_red +vox_mat_white))
				((> (islands (+ p deep (vec3 0.0 4.0 0.0))) 0.0) +vox_mat_grass)
				((> (islands (+ p deep (vec3 0.0 18.0 0.0))) 0.0) +vox_mat_earth)
				(:t +vox_mat_rock)))
		((= scene +vox_scene_halls) (hall-of p))
		((= scene +vox_scene_station) (station-of p))
		((= scene +vox_scene_caves)
			(defq a (sin (* (+ (:y p) (* 6.0 (ragged p))) turn 6.0)))
			(cond ((> a 0.6) +vox_mat_moss) ((< a -0.7) +vox_mat_sand) ((> (sin (* (+ (:x p) (:z p)) turn 3.0)) 0.7) +vox_mat_blue) (:t +vox_mat_rock)))
		((= scene +vox_scene_noise)
			(defq a (+ (lump (+ p 100.0) 16.0) (* 0.05 (ragged p))))
			(cond ((< a 0.3) +vox_mat_sand) ((< a 0.5) +vox_mat_rock) ((< a 0.68) +vox_mat_moss) (:t +vox_mat_red)))
		((= scene +vox_scene_shapes)
			(defq kind (shape-kind p) q (near-one p shape_apart) pick (lattice3 (mod (+ (floor (/ p shape_apart)) 13.0) 17.0)))
			(cond
				;a ball in chequers, or all of it a mirror
				((= kind +vox_shape_ball) (cond
					((< pick 0.4) (if (< (mod (+ (floor (/ (:x p) 8.0)) (floor (/ (:y p) 8.0)) (floor (/ (:z p) 8.0))) 2.0) 0.5) +vox_mat_red +vox_mat_white))
					((< pick 0.65) +vox_mat_chrome)
					((< pick 0.8) +vox_mat_copper)
					(:t +vox_mat_lacquer)))
				((= kind +vox_shape_ring) (cond ((< pick 0.4) +vox_mat_gold) ((< pick 0.7) +vox_mat_chrome) (:t +vox_mat_copper)))
				((= kind +vox_shape_cube) (defq line (mod (+ (abs q) 7.0) 14.0))
					(if (> (+ (if (< (:x line) 1.0) 1.0 0.0) (if (< (:y line) 1.0) 1.0 0.0) (if (< (:z line) 1.0) 1.0 0.0)) 0.5) +vox_mat_white +vox_mat_blue))
				;slats, every other one none
				((= kind +vox_shape_cut) (if (< (mod (:y p) 8.0) 4.0) +vox_mat_none +vox_mat_white))
				(:t +vox_mat_jade)))
		(:t (tower-stuff (city-at p)))))

;is what is at a place smooth, a bit of +vox_is: what has corners to it, the
;towers and the cubes, is not
(defun manner :int (:vec3 at :int scene)
	(if (= scene +vox_scene_towers) (return 0))
	(when (= scene +vox_scene_station)
		(defq q (- (/ (+ at (* 0.5 (float +vox_cell))) fine) hub))
		;the deck about the collar is flat, though that goes down through it
		(if (and (< (:y q) (- glass_low)) (> (:y q) (- (- deck) 8.0)) (> (length (:xz q)) collar_out)) (return 0))
		(return (if (< (station-round q) (min (station-flat q) (station-green q))) +vox_is_smooth 0)))
	(if (= scene +vox_scene_shapes)
		(progn
			(defq kind (shape-kind (/ at fine)))
			(if (or (= kind +vox_shape_cube) (= kind +vox_shape_cut)) (return 0))))
	+vox_is_smooth)

;the way out of what is solid at a place, and how far off it is, voxels: how
;fast the field goes up each way, a voxel either side, and how steep that is
(defun way-off :vec4 (:vec3 at :int scene)
	(defq slope (* 0.5 (vec3
			(- (field (+ at (vec3 1.0 0.0 0.0)) scene) (field (- at (vec3 1.0 0.0 0.0)) scene))
			(- (field (+ at (vec3 0.0 1.0 0.0)) scene) (field (- at (vec3 0.0 1.0 0.0)) scene))
			(- (field (+ at (vec3 0.0 0.0 1.0)) scene) (field (- at (vec3 0.0 0.0 1.0)) scene))))
		steep (length slope))
	(vec4 (if (> steep 0.0001) (/ slope steep) (vec3 0.0 1.0 0.0)) (/ (field at scene) (max steep 0.0001))))
