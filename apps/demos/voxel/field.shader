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

;rings and balls hung about, how big round and how thick a ring is: less than
;a few +vox_dist, ./dist.shader, and it is lost between them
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
;what is thinner than a few +vox_dist is lost between them, so they are few and stout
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
;spokes, and half of how thick it is: as blended of a distance each
;+vox_dist voxels it has holes in it if it is thinner
(defconst dome_glass_half 1.25)
(defun dome-glass :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) in (- (length (+ q (vec3 0.0 glass_low 0.0))) glass_out 5.0))
	(max (max (- (abs in) dome_glass_half) (- (- glass_low) (:y q))) (cut-frame q)))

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

;a chapel on a lawn, its middle, a nave with an aisle to each side and six bays
;long, the west of it where z is most, all of it pointed. How far out from the
;middle the room of the nave and of an aisle is and their walls, how far to
;either end, how far apart its pillars are, and how high the lawn is and the
;floor
(defconst church (vec3 256.0 0.0 256.0) nave_wide 48.0 nave_out 56.0 aisle_wide 96.0 aisle_out 104.0 nave_long 192.0 nave_ends 200.0
	bay_long 64.0 lawn_top 16.0 nave_floor 20.0
	;how high the vaults begin, of the nave and of an aisle, and the arches
	;between them
	nave_spring 176.0 aisle_spring 96.0 arch_spring 80.0
	;how high the ridge of the roof is, and how high that of an aisle begins
	ridge 300.0 lean_to 148.0
	;a tower of the west front, its middle, half of it, how high it is, and its
	;spire's tip
	tower_in 84.0 tower_far 224.0 tower_half 28.0 tower_top 316.0 spire_tip 452.0
	;the sills of the windows, of an aisle, over it, and at the east end, and
	;the rose at the west, how high its middle is and how big it is
	aisle_sill 36.0 high_sill 152.0 east_sill 56.0 rose_at 168.0 rose_big 40.0
	;half as thick as glass is, and how far into its wall from the room
	glass_half 1.0 glass_in 5.0
	;how far out a lamp is hung, and its rod, from over it into the vault
	hung_out 32.0 hung_low 86.0 hung_high 236.0)

;how far out of a pointed arch a place is, by how far it is from its middle and
;how high: half as wide as it is, how far past the middle each of its two arcs
;is struck from, and how high they begin
(defun lancet :float (:float u y wide past begins)
	(- (length (vec2 (+ (abs u) past) (max 0.0 (- y begins)))) wide past))

;the windows, flat, each out of it: of an aisle, of the nave over that, the
;great one at the east end, in three lights, and the rose
(defun aisle-window :float (:float u y)
	(max (lancet u y 20.0 10.0 72.0) (- aisle_sill y)))

(defun high-window :float (:float u y)
	(max (lancet u y 16.0 8.0 184.0) (- high_sill y)))

(defun east-window :float (:float u y)
	(max (max (lancet u y 40.0 20.0 156.0) (- east_sill y)) (- 2.0 (min (abs (- (abs u) 14.0)) (abs (- y 110.0))))))

(defun rose-window :float (:float u y)
	(- (length (vec2 u (- y rose_at))) rose_big))

;which window a place is in the wall of, a +vox_pane, how far across it and up
;it is, and how far through its wall from the glass
(defun pane-at :vec4 (:vec3 q)
	(defq out (abs (:x q)) u (beat (- (:z q) (* 0.5 bay_long)) bay_long))
	(cond
		((> (:z q) (- nave_long 6.0)) (vec4 (:x q) (:y q) (- (:z q) nave_long glass_in) (float +vox_pane_rose)))
		((< (:z q) (- 6.0 nave_long)) (vec4 (:x q) (:y q) (- 0.0 (:z q) nave_long glass_in) (float +vox_pane_east)))
		((> out (* 0.5 (+ nave_out aisle_wide))) (vec4 u (:y q) (- out aisle_wide glass_in) (float +vox_pane_aisle)))
		(:t (vec4 u (:y q) (- out nave_wide glass_in) (float +vox_pane_high)))))

(defun window :float (:float u y :int which)
	(cond
		((= which +vox_pane_rose) (rose-window u y))
		((= which +vox_pane_east) (east-window u y))
		((= which +vox_pane_aisle) (aisle-window u y))
		(:t (high-window u y))))

(defun stained :float (:vec3 q)
	(defq w (pane-at q))
	(max (- (abs (:z w)) glass_half) (window (:x w) (:y w) (int (:w w)))))

;what is in a window: how far out of its first shapes a place is, and of its
;second, and which of a row of them it is by. The two are never in one cell
(defun figures :vec3 (:float u y :int which)
	(cond
		((= which +vox_pane_aisle)
			(vec3 (- (length (vec2 u (- y 56.0))) 14.0) (min (- (length (vec2 u (- y 56.0))) 6.0) (- (length (vec2 u (- y 84.0))) 6.0)) 0.0))
		((= which +vox_pane_high) (vec3 (- (length (vec2 u (- y 184.0))) 8.0) nowhere 0.0))
		((= which +vox_pane_east)
			(defq side (if (> (abs u) 14.0) (- (abs u) 28.0) u) n (floor (/ y 20.0)))
			;none where the bar is
			(vec3 (if (= n 5.0) nowhere (- (length (vec2 side (- y (* 20.0 (+ n 0.5))))) 7.0)) nowhere n))
		(:t (defq v (- y rose_at) r (length (vec2 u v)) a (+ (atan2 v u) round)
				far_one (* (beat a (/ round 12.0)) r) near_one_on (* (beat a (/ round 8.0)) r))
			(vec3 (- (length (vec2 far_one (- r 30.0))) 6.0) (min (- r 5.0) (- (length (vec2 near_one_on (- r 15.0))) 4.0)) 0.0))))

;what a place of a window is of: a border of one colour, by whole cells, as
;the stone is in those; a field, and figures in it. A cell that the edge of a
;figure goes through has the two colours of that, and any other has the one
;and the lead between its panes
(defconst border 5.0 crossed 2.9 lead_half 0.36 quarry 8.0)

(defun glass-of :int (:vec3 q)
	(defq w (pane-at q) which (int (:w w)) u (:x w) y (:y w)
		;the middle of its cell
		cu (* cell_line (+ (floor (/ u cell_line)) 0.5)) cy (* cell_line (+ (floor (/ y cell_line)) 0.5))
		f (figures u y which) c (figures cu cy which) odd (> (mod (+ (floor (/ (:z q) bay_long)) 8.0) 2.0) 0.5)
		lead (< (min (abs (beat (+ u y) quarry)) (abs (beat (- u y) quarry))) lead_half))
	(if (> (window cu cy which) (- border))
		(return (if (= which +vox_pane_high) +vox_mat_ruby (if (= which +vox_pane_rose) +vox_mat_violet +vox_mat_amber))))
	(if (and lead (> (min (abs (:x c)) (abs (:y c))) crossed)) (return +vox_mat_lead))
	(cond
		((= which +vox_pane_aisle) (cond
			((< (:y f) 0.0) +vox_mat_amber)
			((< (:x f) 0.0) (if odd +vox_mat_ruby +vox_mat_emerald))
			(:t (if odd +vox_mat_sapphire +vox_mat_violet))))
		((= which +vox_pane_high) (if (< (:x f) 0.0) +vox_mat_sapphire +vox_mat_opal))
		((= which +vox_pane_east) (if (< (:x f) 0.0) (if (> (mod (:z f) 2.0) 0.5) +vox_mat_ruby (if (> (mod (:z f) 4.0) 1.5) +vox_mat_emerald +vox_mat_opal)) +vox_mat_sapphire))
		((< (:y f) 0.0) +vox_mat_amber)
		((< (:x f) 0.0) +vox_mat_ruby)
		(:t +vox_mat_sapphire)))

;the vault of the nave, two pointed ones across each other in each bay, and
;those of the aisles
(defun nave-vaults :vec2 (:vec3 q)
	(vec2 (lancet (:x q) (:y q) nave_wide 12.0 nave_spring) (lancet (beat (- (:z q) (* 0.5 bay_long)) bay_long) (:y q) (* 0.5 bay_long) 38.0 nave_spring)))

(defun aisle-vault :float (:vec3 q)
	(lancet (- (abs (:x q)) (* 0.5 (+ nave_out aisle_wide))) (:y q) (* 0.5 (- aisle_wide nave_out)) 10.0 aisle_spring))

;the shafts of the pillars, up to where each vault begins
(defun shafts :float (:vec3 q)
	(defq x (abs (:x q)) z (beat (:z q) bay_long))
	(max (- (abs (:z q)) nave_long) (min (max (- (length (vec2 (- x nave_wide) z)) 4.0) (- (:y q) nave_spring))
		(max (- (min (length (vec2 (- x nave_out) z)) (length (vec2 (- x aisle_wide) z))) 4.0) (- (:y q) aisle_spring)))))

;the ribs of the vaults, where two of them meet, from pillar to pillar and
;along the ridge, and those of the aisles
(defun nave-ribs :float (:vec3 q)
	(defq v (nave-vaults q) z (beat (:z q) bay_long))
	(max (- (abs (:z q)) nave_long) (max (- (abs (:x q)) nave_out) (max (- nave_spring (:y q))
		(- (min (min (length v) (length (vec2 (:x v) z))) (length (vec2 (:x v) (:x q)))) 3.0)))))

(defun aisle-ribs :float (:vec3 q)
	(max (max (- (abs (:z q)) nave_long) (- nave_out (abs (:x q)))) (max (max (- (abs (:x q)) aisle_wide) (- aisle_spring (:y q)))
		(- (length (vec2 (aisle-vault q) (beat (:z q) bay_long))) 3.0))))

;the roll round the edge of each arch between the pillars
(defun rolls :float (:vec3 q)
	(max (max (- nave_floor (:y q)) (- (abs (:z q)) nave_long))
		(- (length (vec2 (lancet (beat (- (:z q) (* 0.5 bay_long)) bay_long) (:y q) 24.0 12.0 arch_spring) (* 0.6 (- (abs (:x q)) (* 0.5 (+ nave_wide nave_out)))))) 4.0)))

;the roll round each window, on both faces of its wall
(defun frames :float (:vec3 q)
	(defq w (pane-at q))
	(- (length (vec2 (window (:x w) (:y w) (int (:w w))) (- (abs (+ (:z w) 1.0)) 4.5))) 2.5))

;the rods the lamps hang by, down from the vault
(defun rods :float (:vec3 q)
	(defq u (beat (- (:z q) (* 0.5 bay_long)) bay_long))
	(max (- (max (abs (- (abs (:x q)) hung_out)) (abs u)) 1.0) (max (- (abs (:z q)) nave_long) (max (- hung_low (:y q)) (- (:y q) hung_high)))))

;the pews, a row each 16 steps, two blocks of them, a way between and to each
;side
(defun pews :float (:vec3 q)
	(defq x (abs (:x q)) z (mod (:z q) 16.0) y (- (:y q) nave_floor))
	(max (max (- 8.0 x) (- x 36.0)) (max (max (- -96.0 (:z q)) (- (:z q) 144.0))
		(min (max (- z 4.0) (- y 16.0)) (max (- z 12.0) (max (- y 8.0) (if (< (min (- x 8.0) (- 36.0 x)) 4.0) -1.0 (- 4.0 y))))))))

;the altar, on two steps, and what is on it
(defun altar :float (:vec3 q)
	(defq x (abs (:x q)) z (- (:z q) -164.0) y (- (:y q) nave_floor))
	(min (max (max (- x 40.0) (max (- (:z q) -128.0) (- -192.0 (:z q)))) (- y 4.0)) (min (max (max (- x 32.0) (max (- (:z q) -140.0) (- -192.0 (:z q)))) (- y 8.0))
		(min (max (max (- x 16.0) (- (abs z) 6.0)) (- y 20.0))
			(max (- (abs z) 2.0) (min (max (- x 2.0) (- y 48.0)) (max (- x 10.0) (- (abs (- y 38.0)) 2.0))))))))

;its roofs, and the lean-tos over the aisles
(defun roofs :float (:vec3 q)
	(defq x (abs (:x q)) y (:y q))
	(min (max (- x nave_out) (* 0.67 (- (+ y (* 1.1 x)) ridge))) (max (- x aisle_out) (* 0.89 (- (+ y (* 0.5 (- x nave_out))) lean_to)))))

;what holds the walls up: a pier by each pillar, a spike on it, and from that a
;flying buttress over the aisle to the nave
(defun buttress :float (:vec3 q)
	(defq x (abs (:x q)) y (:y q) z (abs (beat (:z q) bay_long)))
	;none by the towers, which hold that end up
	(max (max (- (:z q) (- nave_long (* 0.5 bay_long))) (- 0.0 nave_ends (:z q))) (min (max (max (- z 8.0) (- aisle_wide x)) (max (- x 120.0) (- y 136.0)))
		(min (max (- (max z (abs (- x 112.0))) (min 8.0 (* 0.25 (- 168.0 y)))) (- 134.0 y))
			(max (- z 4.0) (max (max (- nave_wide x) (- x 114.0)) (- (* 0.61 (abs (- (+ y (* 1.286 (- x nave_out))) 208.0))) 5.0)))))))

;the towers, with openings for their bells, and their spires of eight sides
(defun west-towers :float (:vec3 q)
	(defq at (abs (vec2 (- (abs (:x q)) tower_in) (- (:z q) tower_far))) wide (max (:x at) (:y at)) thin (min (:x at) (:y at)) y (:y q))
	(min (max (max (- wide tower_half) (- y tower_top)) (- (max (lancet thin y 8.0 4.0 272.0) (- 224.0 y))))
		(max (- (max wide (* 0.707 (+ (:x at) (:y at)))) (* 0.18 (- spire_tip y))) (- tower_top y 1.0))))

;the chapel's own, all but what grows round it
(defun chapel :float (:vec3 q)
	(defq x (abs (:x q)) y (:y q) z (abs (:z q)) v (nave-vaults q)
		room (max (- z nave_long) (min (max (min (:x v) (:y v)) (- x nave_wide)) (aisle-vault q)))
		;between the pillars, and the door
		between (max (lancet (beat (- (:z q) (* 0.5 bay_long)) bay_long) y 24.0 12.0 arch_spring) (max (- z nave_long) (- (abs (- x (* 0.5 (+ nave_wide nave_out)))) 5.0)))
		door (max (lancet x y 16.0 8.0 56.0) (- (abs (- (:z q) (* 0.5 (+ nave_long nave_ends)))) 5.0))
		w (pane-at q) through (max (window (:x w) (:y w) (int (:w w))) (- (abs (:z w)) 6.0))
		hollow (max (- nave_floor y) (min (min room between) (min door through))))
	(min (min (min (max (max (roofs q) (- z nave_ends)) (- hollow)) (stained q)) (min (shafts q) (buttress q)))
		(min (min (min (west-towers q) (pews q)) (altar q)) (min (min (rolls q) (min (frames q) (rods q))) (min (nave-ribs q) (aisle-ribs q))))))

;the ground it is on, its paving, and grass a blade a voxel
(defun paving :float (:vec3 q)
	(max (max (- (abs (:x q)) 124.0) (- (:y q) nave_floor)) (- (abs (- (:z q) 24.0)) 232.0)))

(defun sward :float (:vec3 p)
	(- (:y p) lawn_top (* 2.0 (ragged (vec3 (:x p) 0.0 (:z p))))))

(defun chapel-at :float (:vec3 p)
	(defq q (- p church))
	(min (min (paving q) (sward p)) (chapel q)))

;is a cell of the dressed stone round a window, by where its middle is of that,
;an aisle's to the piers each side of it
(defun dressed :bool (:vec4 w)
	(and (< (abs (:z w)) 8.0) (or (/= (int (:w w)) +vox_pane_aisle) (< (abs (:x w)) 24.0)) (< (window (:x w) (:y w) (int (:w w))) 6.5)))

(defun chapel-of :int (:vec3 p)
	;of what it is by the middle of its cell where more than two things meet
	(defq q (- p church) x (abs (:x q)) y (:y q) z (abs (:z q)) mid (* cell_line (+ (floor (/ q cell_line)) 0.5)) w (pane-at mid)
		tiles (mod (+ (floor (/ (:x q) 8.0)) (floor (/ (:z q) 8.0))) 2.0) slates (roofs q))
	(cond
		((< y lawn_top) (if (< y (- lawn_top cell_line)) +vox_mat_earth (if (pale-leaf p) +vox_mat_leaf_pale +vox_mat_leaf)))
		((< (stained q) 0.25) (glass-of q))
		((< y nave_floor) (cond
			((> (paving q) 0.0) (if (pale-leaf p) +vox_mat_leaf_pale +vox_mat_leaf))
			((and (< x aisle_wide) (< z nave_long)) (if (> tiles 0.5) +vox_mat_stone_white +vox_mat_stone_cream))
			(:t +vox_mat_concrete)))
		((< (pews q) 0.5) +vox_mat_oak)
		((< (altar q) 0.1) (cond ((> y (+ nave_floor 20.0)) +vox_mat_gold) ((> y (+ nave_floor 8.0)) +vox_mat_stone_white) (:t +vox_mat_stone_rose)))
		((< (rods q) 0.5) +vox_mat_lead)
		;the vault of the nave, and its ribs
		((and (< x (- nave_out cell_line)) (< (nave-ribs mid) 4.0)) (if (< (nave-ribs q) 0.5) +vox_mat_gold +vox_mat_plaster))
		;dressed stone, the pillars, the arches and round the windows
		((or (< (min (shafts q) (min (rolls q) (aisle-ribs q))) 0.5)
			(dressed w)) +vox_mat_limestone)
		((and (> x nave_out) (< (buttress q) 0.5)) +vox_mat_ashlar)
		((< (west-towers q) 0.5) (if (> y tower_top) +vox_mat_slate +vox_mat_ashlar))
		;the roofs' slates, over their walls
		((and (< z nave_ends) (> slates -4.0) (or (> (+ y (* 1.1 x)) (- ridge 8.0)) (and (> x nave_out) (> (+ y (* 0.5 (- x nave_out))) (- lean_to 5.0))))) +vox_mat_slate)
		((and (< x nave_wide) (< z nave_long) (> y nave_spring)) +vox_mat_plaster)
		(:t +vox_mat_ashlar)))

;how it is, the bits of +vox_is: its floor, its pews, its glass and its towers'
;walls are voxels as they are, its pillars, its vaults and the rolls round its
;openings are round, and its roofs, its spires and what holds it up are of cut
;stone, faceted
(defun chapel-manner :int (:vec3 q)
	(defq w (pane-at q) x (abs (:x q)) y (:y q) z (abs (:z q)))
	(cond
		((< y (+ nave_floor 2.0)) 0)
		((and (< z nave_long) (< (min (min (pews q) (altar q)) (rods q)) 4.0)) 0)
		;the glass, in the middle of its wall
		((and (< (abs (:z w)) 4.0) (< (window (:x w) (:y w) (int (:w w))) 2.0)) 0)
		;the dressed stone round a window, to the joint of it
		((dressed w) +vox_is_smooth)
		;out of doors, over the aisles and beyond them, but for the piers
		((and (< z (+ nave_long cell_line)) (if (> y lean_to) (> x (- nave_out cell_line)) (> x (- aisle_out cell_line)))) (if (and (<= y 132.0) (> x aisle_out)) 0 +vox_is_cut))
		((< (min (shafts q) (rolls q)) 4.0) +vox_is_smooth)
		;the towers, all but the heads of their openings, and the piers
		((and (> (:z q) nave_ends) (< y (- tower_top 4.0))) (if (< (abs (- y 278.0)) 9.0) +vox_is_cut 0))
		((and (>= x aisle_out) (<= y 132.0)) 0)
		;in its rooms, up to their vaults
		((and (< z (+ nave_long cell_line)) (or (and (< x (+ nave_wide cell_line)) (< y (+ nave_spring 66.0))) (and (< x (- aisle_out 4.0)) (< y (+ aisle_spring 32.0))))) +vox_is_smooth)
		(:t +vox_is_cut)))

;an island that hangs in the air, flat on top, with one thing on it: how deep
;it is in the middle, and how much of that is earth
(defconst afloat_deep 46.0 afloat_earth 8.0)

;by a place from the middle of its top, and how far out that is, 1 at its edge
(defun afloat :float (:vec3 q :float out)
	(defq ragged_by (* 5.0 (- (lump (+ q (vec3 300.0)) 18.0) 0.5)))
	(max (:y q) (* 0.8 (- (* afloat_deep (- (* out out) 1.0)) (:y q) ragged_by))))

;its grass, its earth and its rock
(defun afloat-of :int (:vec3 p q)
	(cond
		;the turf a whole cell deep, as its two greens are all that one can have
		((> (:y q) (- cell_line)) (if (> (ragged p) 0.0) +vox_mat_grass +vox_mat_leaf))
		((> (:y q) (- (- 0.0 afloat_earth) (* 4.0 (ragged p)))) +vox_mat_earth)
		(:t +vox_mat_rock)))

;a hall for a machine of marbles, ./works.inc, on a lawn, on an island of its
;own: a floor of chequers, a wall of two rows of round headed windows, a
;gallery on columns half way up it, with a rail on turned posts, and a roof
;that is glass in the middle. Where the middle of its floor is, how far out its
;walls are and how thick, how high its roof is and how thick, and how far out
;the glass of that is, how far apart its bars, and where that lies in it
(defconst works_mid (vec3 256.0 64.0 256.0) works_wall 128.0 works_thick 16.0 works_high 128.0 works_roof 8.0 works_glass 72.0 works_bar 24.0 works_pane 4.0
	;how far out its bit of grass goes
	works_grass 170.0
	;how wide a bay is, half how wide its windows are, where the two of them
	;begin and where their heads do
	works_bay 64.0 light_wide 14.0 light_low 8.0 light_head 28.0 light_up 68.0 light_up_head 96.0
	;the gallery: how far out its edge is, its floor and how thick that is, and
	;the columns under it, how far out and how big round
	deck_edge 112.0 deck_top 52.0 deck_thick 4.0 column_out 116.0 column_big 3.0
	;its rail: how far out, how high and how thick, and how far apart its posts are
	guard_out 114.0 guard_high 15.0 guard_thick 2.0 guard_apart 8.0
	;how thick a post is, and how much more its belly, its head and its foot
	;are; how far it goes into what it stands on, and how far under its middle a rail goes
	post_thick 1.5 turned_belly 0.9 turned_head 0.7 turned_foot 0.8 let_in 3.0 rail_under 2.5
	;the dressed stone round a window: how wide it is, and how far it stands out, rounded
	dress_wide 3.0 dress_out 1.5
	;the posts the lamps are on, how thick and how high, and their foot
	lamp_post 2.2 lamp_top 31.5
	;how much thinner it is at its neck, that the lamp on it throws no shadow of, and from how high
	lamp_neck 1.4 lamp_neck_low 12.0 lamp_neck_high 25.0
	;what stands on the floor stands up from it for so far, and then comes in
	foot_up 2.0)

;how far out a place is of a square that has round corners from so far out on
(defun squarish :float (:vec2 at :float half_wide)
	(+ half_wide (length (max (- (abs at) half_wide) (vec2 0.0)))))

;a place from the middle of the floor: how far out by the nearest wall, how
;far along that from the middle of it, and how high
(defun in-works :vec3 (:vec3 p)
	(defq q (- p works_mid) x (abs (:x q)) z (abs (:z q)))
	(vec3 (max x z) (min x z) (:y q)))

;how far out of a window, by how far across it a place is and how high, from
;its sill to where its head begins
(defun light-of :float (:float u h sill head)
	(max (- (length (vec2 u (max 0.0 (- h head)))) light_wide) (- sill h)))

(defun lights :float (:float n h)
	(defq u (beat (- n (* 0.5 works_bay)) works_bay))
	(min (light-of u h light_low light_head) (light-of u h light_up light_up_head)))

;the dressed stone round an opening, by how far out of that a place is and how
;far out of the wall it is in: a band that stands out of that, its edges round
(defun dressing :float (:float off out)
	(defq at (abs (vec2 (- off (* 0.5 dress_wide)) out)) q (- at (vec2 (- (* 0.5 dress_wide) 1.0) (- dress_out 1.0))))
	(- (+ (length (max q (vec2 0.0))) (min (max (:x q) (:y q)) 0.0)) 1.0))

;a post turned on a lathe, by how far off its middle a place is and how high,
;of so many
(defun lathed :float (:float off h high)
	(defq up (clamp (/ h high) 0.0 1.0))
	(- off post_thick (* turned_belly (pow (max 0.0 (sin (* 3.1416 (sqrt up)))) 4.0)) (* turned_head (ease 0.85 1.0 up)) (* turned_foot (ease 0.12 0.0 up))))

;the rail of the gallery on its turned posts, let in to the floor of it
(defun guard :float (:float m n h)
	(defq up (- h deck_top) out (- n guard_out))
	(min (max (- (length (vec2 (- m guard_out) (- up guard_high))) guard_thick) out)
		(max (max (lathed (length (vec2 (- m guard_out) (beat n guard_apart))) up guard_high) (- out 2.0)) (max (- up guard_high) (- (- 0.0 up) let_in)))))

;how much wider what stands on a floor is at its foot, up from that so far, out
;of it with an edge and not run out to nothing, as that is a ragged line
(defun foot-of :float (:float h more high)
	(* more (- 1.0 (ease foot_up high h))))

;the columns under the gallery, at each end of a bay, that spread into it and into the floor
(defun columns :float (:float m n h)
	(defq at (if (> n (- column_out (* 0.25 works_bay))) (- n column_out) (beat n works_bay)) near (min h (- (- deck_top deck_thick) h)))
	(max (- (length (vec2 (- m column_out) at)) column_big (foot-of near 3.0 7.0)) (- h (- deck_top 2.0))))

;where a lamp stands: along the back, in the corners and down the left, by which
;of the four each way of the rooms of lamps in the hall it is in, from 0
(defun has-lamp :bool (:float i k)
	(or (< k 0.5) (or (< i 0.5) (and (> i 2.5) (> k 2.5)))))

(defun lamp-posts :float (:vec3 p)
	(defq q (- p works_mid) at (+ (floor (/ (:xz q) works_bay)) 2.0) from (- (:xz q) (* works_bay (- at 1.5))) h (:y q))
	(if (or (or (< (min (:x at) (:y at)) -0.5) (> (max (:x at) (:y at)) 3.5)) (not (has-lamp (:x at) (:y at)))) (return nowhere))
	(max (- (length from) (- (+ lamp_post (foot-of h 4.0 9.0)) (* lamp_neck (ease lamp_neck_low lamp_neck_high h)))) (- h lamp_top)))

(defun works :float (:vec3 p)
	(defq q (- p works_mid) s (in-works p) m (:x s) n (:y s) h (:z s)
		wall_in (max (max (- works_wall m) (- m works_wall works_thick)) (max (- h works_high works_roof) (- (lights n h))))
		bar_off (- (min (abs (beat (:x q) works_bar)) (abs (beat (:z q) works_bar))) 2.0)
		roof_in (max (max (- works_high h) (- h works_high works_roof)) (max (- m works_wall 4.0) (min (- works_glass m) (min bar_off (- (abs (- h works_high works_pane)) 2.0)))))
		deck_in (max (max (- deck_edge m) (- m works_wall 4.0)) (max (- h deck_top) (- deck_top deck_thick h))) stands (min (columns m n h) (lamp-posts p)))
	;what stands on the floor is there alone where it does, as the two in the
	;one voxel are run together, and that is a ragged line round it
	(if (and (>= h 0.0) (and (< h foot_up) (< stands foot_up))) (return stands))
	(min (min (afloat q (/ (squarish (:xz q) works_wall) works_grass)) (min (min wall_in (dressing (max (lights n h) (* 2.0 (- n works_wall))) (- (abs (- m works_wall (* 0.5 works_thick))) (* 0.5 works_thick)))) roof_in)) (min deck_in (min (guard m n h) stands))))

(defun works-of :int (:vec3 p)
	(defq q (- p works_mid) s (in-works p) m (:x s) n (:y s) h (:z s) tiles (mod (+ (floor (/ (:x p) 16.0)) (floor (/ (:z p) 16.0))) 2.0))
	(cond
		;the floors, chequers with a band of brass round them, parquet under the
		;gallery, and out of doors a path and then a lawn
		((< h (- cell_line)) (afloat-of p q))
		((< h 0.0)
			(cond
				((< m 104.0) (if (> tiles 0.5) +vox_mat_marble +vox_mat_satin_white))
				((< m 108.0) +vox_mat_brass)
				((< m works_wall) (if (> (mod (+ (floor (/ (:x p) 8.0)) (floor (/ (:z p) 8.0))) 2.0) 0.5) +vox_mat_parquet_dark +vox_mat_parquet_pale))
				((< m (+ works_wall works_thick 8.0)) +vox_mat_limestone)
				(:t (afloat-of p q))))
		((< (lamp-posts p) 0.7) +vox_mat_brass)
		((and (> m (- works_wall 4.0)) (< (lights n h) (+ dress_wide 0.3)) (< (abs (- m works_wall (* 0.5 works_thick))) (+ (* 0.5 works_thick) dress_out 0.3)) (< n works_wall)) +vox_mat_limestone)
		((> h works_high)
			(cond
				((> m works_glass) (if (> m works_wall) +vox_mat_slate +vox_mat_plaster))
				((< (min (abs (beat (:x q) works_bar)) (abs (beat (:z q) works_bar))) 2.0) +vox_mat_brass)
				(:t +vox_mat_pane)))
		((< m works_wall)
			(cond
				((and (> h (- deck_top deck_thick)) (< h deck_top)) (if (< m column_out) +vox_mat_walnut +vox_mat_oak))
				((< h deck_top) +vox_mat_satin_green)
				((< h (- (+ deck_top guard_high) rail_under)) +vox_mat_walnut_up)
				(:t +vox_mat_walnut)))
		((< m (+ works_wall 4.0)) (if (or (< h 4.0) (and (> h 56.0) (< h 60.0))) +vox_mat_brass +vox_mat_satin_cream))
		(:t +vox_mat_ashlar)))

;the round heads of its windows are cut, its columns and what its lamps stand on
;are smooth, and its rail is of voxels half as big
(defun works-manner :int (:vec3 p)
	(defq s (in-works p) m (:x s) n (:y s) h (:z s))
	(cond
		;all of a wall between its bands, so what is round and what is flat of it is of one kind
		((and (> m (- works_wall 4.0)) (< n (- works_wall 4.0)) (> h 4.0) (< (abs (- h 58.0)) 54.0) (> (abs (- h (- deck_top 2.0))) 4.0)) +vox_is_smooth)
		((and (> m (- works_wall 4.0)) (< (abs (lights n h)) (+ dress_wide 3.0))) +vox_is_smooth)
		((> m works_wall) 0)
		((and (> m (- guard_out 6.0)) (< m (+ guard_out 6.0)) (> h deck_top) (< h (+ deck_top guard_high 8.0))) (+ +vox_is_smooth +vox_is_split))
		((and (> h 0.0) (< h (- deck_top deck_thick))) +vox_is_smooth)
		(:t 0)))

;a castle in a round moat, on an island of its own. What is
;carved is what stands: the ground, the round towers, the gate, and a hall with
;tall windows. The walls between its towers, a tower in its yard and the panes
;of its windows are loose, ./castle.inc, that are asleep till they are hit.
;Where the middle of its yard is, on the ground, and how far out its walls are
(defconst keep (vec3 256.0 48.0 256.0) keep_wall 100.0 keep_out 236.0
	;how big round a tower is, and one of the gate's and how far to each side
	;that is, how high they are, and their roofs over that
	keep_tower 18.0 keep_high 80.0 keep_roof 52.0 gate_tower 15.0 gate_side 27.0 gate_high 68.0 gate_roof 38.0
	;what each stands on: how high, and where the middle of one of the gate's is and half how wide, clear of its way
	plinth_high 4.0 gate_foot 28.0 gate_foot_out 16.0
	;the gate: half how thick, how high, and half how wide its way is
	gate_half 6.0 gate_top 52.0 gate_way 9.0
	;the moat, from how far out to how far, how deep its water is under the ground
	moat_in 172.0 moat_out 200.0 moat_low 4.0 bridge_side 10.0
	;the hall, how far back, half how long and how deep out of doors, how thick
	;its walls, and how high to its roof, and that to its ridge
	great_back 32.0 great_long 56.0 great_deep 28.0 great_thick 4.0 great_high 56.0 great_ridge 32.0
	;its windows: how far apart, half how wide, where they begin and where their
	;round heads do, and half how thick a head's glass is
	great_bay 24.0 great_light 6.0 great_sill 8.0 great_head 40.0 great_glass 1.0
	;the round window of each end, how high its middle, how big, and half how wide a door is
	great_rose 56.0 great_rose_big 10.0 great_door 6.0)

;a round tower, by how far off its middle a place is and how high, its head
;wider, that its teeth stand on, ./castle.inc, a roof of slate in those, and slits in its walls
(defun round-tower :float (:vec2 from :float h big high tall)
	(defq off (length from) slit (min (abs (:x from)) (abs (:y from))))
	(min (max (max (- off big) (- h high)) (- (max (max (- slit 1.0) (- (abs (- h (* 0.55 high))) 6.0)) (- big off 3.0))))
		(min (max (- off big 4.0) (max (- (- high 8.0) h) (- h high)))
			(max (* 0.88 (- off (* (- big 1.0) (- 1.0 (/ (- h high) tall))))) (- high h 1.0)))))

(defun moat-at :float (:vec3 q)
	(length (:xz q)))

;the ground, all but the moat
(defun island :float (:vec3 q)
	(defq m (moat-at q))
	(max (afloat q (/ (moat-at q) keep_out)) (- (max (max (- moat_in m) (- m moat_out)) (- (- 0.0 moat_low) (:y q))))))

;the gate between its two towers, with teeth on it, and the bridge to it
(defun gate :float (:vec3 q)
	(defq x (abs (:x q)) z (abs (- (:z q) keep_wall)) h (:y q))
	(min (max (max (- x gate_side) (- z gate_half)) (max (- h gate_top (if (> (beat (:x q) 8.0) 0.0) 6.0 0.0)) (- (max (- (length (vec2 x (max 0.0 (- h 24.0)))) gate_way) (- 0.0 h 1.0)))))
		(max (max (- x bridge_side) (- (abs (- (:z q) 186.0)) 20.0)) (max (- h 1.0) (- -3.0 h)))))

;a place from the middle of the hall's floor, and across its nearest window, how high, and how
;far out of the middle of the wall that is in
(defun in-great :vec3 (:vec3 q)
	(+ q (vec3 0.0 0.0 great_back)))

(defun great-pane :vec3 (:vec3 g)
	(vec3 (if (< (abs (:x g)) (* 2.0 great_bay)) (beat (- (:x g) (* 0.5 great_bay)) great_bay) great_bay) (:y g) (+ (- (abs (:z g)) great_deep) (* 0.5 great_thick))))

(defun great-window :float (:vec3 w)
	(max (- (length (vec2 (:x w) (max 0.0 (- (:y w) great_head)))) great_light) (- great_sill (:y w))))

;how far out of the round window of an end, and of its door
(defun great-rose :float (:vec3 g)
	(- (length (vec2 (:z g) (- (:y g) great_rose))) great_rose_big))

(defun great-door :float (:vec3 g)
	(max (- (length (vec2 (:z g) (max 0.0 (- (:y g) 16.0)))) great_door) (- 0.0 (:y g) 1.0)))

;how far over its roof, down from its ridge to each side
(defun great-slope :float (:vec3 g)
	(* 0.66 (- (+ (:y g) (* 1.143 (abs (:z g)))) great_high great_ridge)))

;the glass that is set in it, that nothing breaks: the heads of its windows, and its round ones
(defun great-set :float (:vec3 g)
	(defq w (great-pane g))
	(min (max (max (great-window w) (- great_head (:y w))) (- (abs (:z w)) great_glass))
		(max (great-rose g) (- (abs (- (abs (:x g)) great_long (* -0.5 great_thick))) great_glass))))

(defun great :float (:vec3 q)
	(defq g (in-great q) x (abs (:x g)) z (abs (:z g)) h (:y g) slope (great-slope g) w (great-pane g)
		in (max (max (- x great_long (- great_thick)) (- z great_deep (- great_thick))) (max (+ slope 4.0) (- 0.0 h)))
		round_them (min (dressing (great-window w) (- (abs (:z w)) (* 0.5 great_thick))) (dressing (min (great-rose g) (great-door g)) (- (abs (- x great_long (* -0.5 great_thick))) (* 0.5 great_thick))))
		walls (max (max (- x great_long) (- z great_deep)) (max (+ slope 1.0) (- 0.0 h 4.0)))
		cuts (min (max (great-window w) (- (abs (:z w)) 6.0)) (max (min (great-rose g) (great-door g)) (- (abs (- x great_long (* -0.5 great_thick))) 6.0))))
	(min (min (min (max walls (- (min in cuts))) (max round_them (- 0.0 h))) (great-set g))
		(min (max (max slope (- -4.0 slope)) (max (- x great_long 3.0) (- (- great_high 4.0) h)))
			;what holds its walls up, a pier between two windows
			(max (max (- (abs (beat (:x g) great_bay)) 2.0) (- x great_long)) (max (- z great_deep 6.0) (max (- great_deep z) (- (+ h (* 1.2 (- z great_deep))) 44.0)))))))

;each on a square of stone, that its round wall ends on and not in the grass
(defun castle-towers :float (:vec3 q)
	(defq x (abs (:x q)) z (abs (- (abs (:z q)) keep_wall)) h (:y q)
		plinths (min (- (max (abs (- x keep_wall)) z) keep_tower) (max (- (abs (- x gate_foot)) gate_foot_out) (max (- z gate_foot_out) (- 0.0 (:z q))))))
	(min (max plinths (- h plinth_high))
		(min (round-tower (- (abs (:xz q)) keep_wall) h keep_tower keep_high keep_roof)
			(round-tower (vec2 (- x gate_side) (- (:z q) keep_wall)) h gate_tower gate_high gate_roof))))

(defun castle :float (:vec3 p)
	(defq q (- p keep))
	(min (min (island q) (max (max (- moat_in (moat-at q) 2.0) (- (moat-at q) moat_out 2.0)) (+ (:y q) moat_low)))
		(min (castle-towers q) (min (gate q) (great q)))))

;the colours of its glass, one to a cell, as a pane is, by which of its rings and its leaves
(defun rose-of :int (:vec3 g)
	(defq at (vec2 (:z g) (- (:y g) great_rose)) out (length at) leaf (mod (floor (* 1.9099 (+ (atan2 (:y at) (:x at)) 3.1416))) 2.0))
	(cond ((< out 3.0) +vox_mat_amber) ((< out 7.0) (if (> leaf 0.5) +vox_mat_ruby +vox_mat_sapphire)) (:t (if (> leaf 0.5) +vox_mat_emerald +vox_mat_violet))))

(defun castle-of :int (:vec3 p)
	(defq q (- p keep) g (in-great q) h (:y q) m (moat-at q) towers_off (castle-towers q) x (abs (:x g)) z (abs (:z g))
		at (- (abs (:xz q)) keep_wall) corner (< (length at) (+ keep_tower 8.0))
		by_gate (< (length (vec2 (- (abs (:x q)) gate_side) (- (:z q) keep_wall))) (+ gate_tower 6.0)))
	(cond
		((< (great-set g) 0.3) (defq mid (* cell_line (+ (floor (/ g cell_line)) 0.5)))
			(if (< x (- great_long great_thick)) (if (> (abs (:x (great-pane mid))) cell_line) +vox_mat_sapphire +vox_mat_amber) (rose-of mid)))
		((< towers_off 0.5) (cond
			((and corner (> h keep_high) (< (length at) (+ keep_tower 0.0))) +vox_mat_slate)
			((and by_gate (> h gate_high) (not corner) (< (length (vec2 (- (abs (:x q)) gate_side) (- (:z q) keep_wall))) gate_tower)) +vox_mat_slate)
			(:t +vox_mat_ashlar)))
		((and (< (abs (:x q)) bridge_side) (> (:z q) 164.0) (< (:z q) 208.0) (> h -4.0)) +vox_mat_oak)
		((< (gate q) 0.5) +vox_mat_ashlar)
		((and (> h 0.0) (< x (+ great_long 4.0)) (< z (+ great_deep 8.0)))
			(cond
				((> (great-slope g) -4.0) (if (< h (- great_high 4.0)) +vox_mat_ashlar +vox_mat_slate))
				((or (< (great-window (great-pane g)) (+ dress_wide 0.3)) (and (> x (- great_long great_thick 2.0)) (< (min (great-rose g) (great-door g)) (+ dress_wide 0.3)))) +vox_mat_limestone)
				(:t +vox_mat_ashlar)))
		((and (> m moat_in) (< m moat_out)) (if (> h (- (- 0.0 moat_low) cell_line)) +vox_mat_water (afloat-of p q)))
		((< h 0.5) (cond
			((and (< x great_long) (< z great_deep)) (if (> (mod (+ (floor (/ (:x p) 8.0)) (floor (/ (:z p) 8.0))) 2.0) 0.5) +vox_mat_satin_white +vox_mat_satin_cream))
			((and (> h -4.0) (< (abs (:x q)) 12.0) (> (:z q) 0.0)) +vox_mat_limestone)
			(:t (afloat-of p q))))
		(:t (afloat-of p q))))

;its towers are round, its roof and the heads of its windows of cut stone, and the rest voxels as they are
(defun castle-manner :int (:vec3 p)
	(defq q (- p keep) g (in-great q) h (:y q) m (moat-at q))
	(cond
		;its glass, in the middle of a wall
		((and (< (great-set g) 0.0) (< (min (great-window (great-pane g)) (max (great-rose g) (- (- great_long great_thick 2.0) (abs (:x g))))) -2.5)) 0)
		((and (> h plinth_high) (< (castle-towers q) 4.0)) +vox_is_smooth)
		((and (> h 24.0) (< (gate q) 4.0) (< h (- gate_top 4.0))) +vox_is_cut)
		((and (> h great_high) (< (abs (great-slope g)) 9.0)) +vox_is_cut)
		((and (> h -2.0) (< (abs (:x g)) (- great_long great_thick 2.0)) (< (abs (great-window (great-pane g))) 6.0) (> (abs (:z g)) (- great_deep great_thick 4.0)) (< (abs (:z g)) (+ great_deep 4.0))) +vox_is_smooth)
		((and (> h -2.0) (> (abs (:x g)) (- great_long great_thick 4.0)) (< (abs (:x g)) (+ great_long 4.0)) (< (abs (min (great-rose g) (great-door g))) 6.0)) +vox_is_smooth)
		((and (> h 28.0) (< h great_high) (> (abs (:z g)) great_deep) (< (abs (:z g)) (+ great_deep 8.0)) (< (abs (:x g)) great_long)) +vox_is_cut)
		(:t 0)))

;a clock that stands free, in a cabinet of walnut: what goes round in it is loose, and
;so are the panes of its three sides of glass, ./clock.inc.
;Where the middle of its floor is, how far that is over the ground, how far out the
;ground goes, and its frame, from and to, and how high it is inside
(defconst case_mid (vec3 256.0 80.0 256.0) case_step 16.0 case_ground 168.0 case_in 84.0 case_out 92.0 case_high 176.0
	;what each side is parted by, half how wide, and how high the middle of the one across is
	case_bar 4.0 case_across 88.0
	;its dial, the front of it: how high its middle, how far out its opening goes, the
	;ring its marks are in, the middle of those and half how high they are, how far out
	;the inner ring is, half how thick it all is, and how far out the wood round it goes
	dial_high 92.0 dial_out 64.0 dial_rim 59.0 dial_marks 49.0 dial_mark 7.5 dial_in 39.5 dial_thick 2.0 dial_round 78.0
	;its marks: half how wide a stroke is, how far apart two are, and half how wide a V is at its top
	mark_wide 0.95 mark_apart 3.4 mark_vee 2.6
	;where its lamps hang, how far to each side, how high, and how thick what they hang by
	case_lamp 80.0 case_lamp_high 160.0 case_rod 1.0
	;the balls on its corners, how big and how high
	case_ball 7.0 case_ball_high 202.0)

;how far off a stroke that leans, by how far a place is across it
(defun one-stroke :float (:float u v)
	(max (- (abs u) mark_wide) (- (abs v) dial_mark)))

;the V and the X of the marks, about their middles
(defun vee :float (:float u v)
	(max (- (* 0.95 (abs (- (abs u) (* mark_vee (/ (+ v dial_mark) (* 2.0 dial_mark)))))) mark_wide) (- (abs v) dial_mark)))

(defun ex :float (:float u v)
	(max (- (* 0.95 (abs (- (abs u) (* mark_vee (/ (abs v) dial_mark))))) mark_wide) (- (abs v) dial_mark)))

;a number of the dial, 1 to 12, in its strokes: a V or an X, or none, and how many
;ones, after it but for nine; u is across, as it is read, and v out from the middle
(defun numeral :float (:float u v :int hour)
	(defq big (if (> hour 4) (* 2.0 (+ mark_vee mark_wide)) 0.0) n (cond ((< hour 5) (float hour)) ((< hour 9) (float (- hour 5))) ((= hour 9) 1.0) (:t (float (- hour 10))))
		wide (+ big (* mark_apart n)) from (+ u (* 0.5 wide)) before (= hour 9) out nowhere)
	(when (> big 0.0)
		(defq at (- from (* 0.5 big) (if before mark_apart 0.0)))
		(setq out (if (< hour 9) (vee at v) (ex at v))))
	(when (> n 0.5)
		(defq at (- from (if before 0.0 big)) which (clamp (floor (/ at mark_apart)) 0.0 (- n 1.0)))
		(setq out (min out (one-stroke (- at (* mark_apart (+ which 0.5))) v))))
	out)

;the dial, across, up from its middle, read from out of doors: its two rings, its
;numbers between them, and four stays to the boss its hands are on
(defun dial :float (:vec2 at)
	(defq out (length at) step (/ 6.2832 12.0) a (atan2 (:x at) (:y at)) which (floor (+ (/ a step) 0.5)) off (- a (* which step))
		hour (- 12 (int (mod (- 24.0 which) 12.0))))
	(min (min (- dial_rim out) (- (abs (- out dial_in)) 1.2))
		(min (numeral (* out (sin off)) (- (* out (cos off)) dial_marks) hour)
			(min (- out 5.0) (max (- (min (abs (:x at)) (abs (:y at))) 0.9) (- out dial_in))))))

(defun case-lamps :float (:vec3 q)
	(max (- (length (- (abs (:xz q)) case_lamp)) case_rod) (- case_lamp_high (:y q))))

;the balls on its corners, each on a neck
(defun case-balls :float (:vec3 q)
	(defq from (- (abs (:xz q)) case_in) up (- (:y q) case_ball_high))
	(min (- (length (vec3 (:x from) up (:y from))) case_ball) (max (- (length from) 3.0) (abs up))))

;a flat ring of boards about it, from low to high and out so far
(defun slab :float (:float m h low high out)
	(max (- m out) (max (- low h) (- h high))))

(defun clock :float (:vec3 p)
	(defq q (- p case_mid) x (abs (:x q)) z (abs (:z q)) h (:y q) m (max x z) n (min x z) dial_at (vec2 (:x q) (- h dial_high))
		dial_off (- (length dial_at) dial_out) deep (abs (+ (:z q) (* 0.5 (+ case_in case_out)))) half (* 0.5 (- case_out case_in))
		frame (max (max (- case_in m) (- m case_out)) (max (- (- h) case_step) (- h case_high)))
		;the front is the dial in a ring of wood, the bars that hold it end at that, and
		;the rest are lights, and so is the top
		in_ring (if (< (:z q) 0.0) (- 0.0 dial_off) (- 0.0 nowhere))
		board (max (max (+ (:z q) case_in) (- 0.0 dial_off)) (max (- (+ dial_off dial_out) dial_round) frame))
		bars (max (max frame in_ring) (min (- case_in n) (min (- n case_bar) (min (- (abs (- h case_across)) case_bar) h))))
		foot (min (slab m h (- case_step) (- 6.0 case_step) 104.0) (min (slab m h (- 6.0 case_step) (- 10.0 case_step) 98.0) (slab m h (- case_step) 0.0 case_out)))
		head (min (max (min (slab m h case_high (+ case_high 8.0) 98.0) (min (slab m h (+ case_high 8.0) (+ case_high 14.0) 104.0) (slab m h (+ case_high 14.0) (+ case_high 20.0) 94.0))) (min (- (- case_in 4.0) m) (max (- n case_bar) (- h case_high 8.0))))
			;the glass of the top
			(slab m h (+ case_high 4.0) (+ case_high 6.0) (- case_in 4.0))))
	(min (min (min board bars) (min (max (dial dial_at) (max dial_off (- deep dial_thick))) (max (dressing dial_off (- deep half)) (:z q))))
		(min (min foot head) (min (min (max (case-lamps q) (- h case_high)) (case-balls q))
			(afloat (+ q (vec3 0.0 case_step 0.0)) (/ (squarish (:xz q) case_out) case_ground))))))

(defun clock-of :int (:vec3 p)
	(defq q (- p case_mid) x (abs (:x q)) z (abs (:z q)) h (:y q) m (max x z) dial_off (- (length (vec2 (:x q) (- h dial_high))) dial_out)
		in_front (and (< (:z q) (- 0.0 case_in -2.0)) (< m (+ case_out 3.0))))
	(cond
		((< h (- case_step)) (if (and (< m 128.0) (> h (- 0.0 case_step cell_line))) +vox_mat_limestone (afloat-of p (+ q (vec3 0.0 case_step 0.0)))))
		((> h (- case_ball_high case_ball 3.0)) +vox_mat_brass)
		((and (> h (+ case_high 2.0)) (and (< m (- case_in 4.0)) (> (min x z) case_bar))) +vox_mat_pane)
		((and (< (case-lamps q) 0.7) (< h case_high)) +vox_mat_brass)
		;what its dial is of, and the brass about it
		((and in_front (< dial_off 0.0) (> h 0.0)) (if (< dial_off -3.0) +vox_mat_dark (if (< (abs (- z (* 0.5 (+ case_in case_out)))) (+ dial_thick 0.6)) +vox_mat_dark +vox_mat_brass)))
		((and in_front (< dial_off (+ dress_wide 0.3))) +vox_mat_brass)
		((and (> m case_out) (> h -8.0) (< h 8.0)) +vox_mat_brass)
		((and (< h 0.0) (< m case_in) (> h (- cell_line)))
			(if (< (abs (- (length (:xz q)) 80.0)) 2.0) +vox_mat_brass (if (> (mod (+ (floor (/ (:x p) 8.0)) (floor (/ (:z p) 8.0))) 2.0) 0.5) +vox_mat_parquet_dark +vox_mat_parquet_pale)))
		((and (> h (+ case_high 8.0)) (< h (+ case_high 12.0))) +vox_mat_brass)
		((< h (- 4.0 case_step)) +vox_mat_stone_green)
		((< h 0.0) +vox_mat_walnut)
		((and (< h case_high) (< m case_out)) +vox_mat_walnut_up)
		(:t +vox_mat_walnut)))

;its dial is of voxels half as big, and what is round of it is
(defun clock-manner :int (:vec3 p)
	(defq q (- p case_mid) h (:y q) dial_off (- (length (vec2 (:x q) (- h dial_high))) dial_out))
	(cond
		((and (< (:z q) (- 6.0 case_in)) (> (:z q) (- 0.0 case_out 6.0)) (> h 0.0) (< dial_off (+ dress_wide 4.0))) (if (< dial_off -2.0) (+ +vox_is_smooth +vox_is_split) +vox_is_smooth))
		((and (< (case-lamps q) 4.0) (< h case_high)) +vox_is_smooth)
		((> h (+ case_high 20.0)) +vox_is_smooth)
		(:t 0)))

;a garden of what a voxel can be, on and on: a pool with a knot over it, and
;round that eight things, each on a foot that grows out of the floor, and a rope
;of two strands over each way to the next garden, grown out of its hills. How
;high its floor is, how far out the things are and how high their middles, how
;big round one is, and its foot: how big round, how high, and how far it
;spreads into the floor
(defconst yard (vec3 256.0 0.0 256.0) yard_floor 60.0 yard_out 172.0 yard_ways 8.0 yard_high 120.0 yard_big 28.0
	foot_wide 18.0 foot_top 84.0 foot_melt 14.0
	;how high its hills go, and how rough the line is where the grass begins
	yard_hill 40.0 yard_ragged 0.06
	;the pool: how big round, its bed and its water, how high that ripples, and
	;how close, and the rim
	pond 95.0 pond_bed 44.0 pond_top 51.4 pond_wave 0.45 pond_waves 0.42 pond_rim 4.5
	;the knot: how high, how far round, how far out its strands are and how thick
	knot_high 176.0 knot_out 62.0 knot_wide 22.0 knot_thick 10.0
	;a rope: how high it goes, how far out its strands are, how thick, how
	;many turns they make, and how far it spreads into a hill
	rope_out 66.0 rope_wide 6.5 rope_thick 6.0 rope_turns 7.0 rope_melt 16.0
	;how near what is of one colour a voxel is to be of it
	yard_near 0.7)

;the things
(enums +vox_piece_of 0
	(enum ways sheet drops twist nest band sponge bubble))

;how far from two strands that go round one another as they go round a ring
;flat about 0, so many turns: with a half over, the two are the one
(defun strands :float (:vec3 p :float out wide thick turns)
	(defq a (* turns (atan2 (:z p) (:x p))) flat (vec2 (- (length (:xz p)) out) (:y p)) on (vec2 (cos a) (sin a)))
	(- (length (vec2 (- (abs (dot flat on)) wide) (- (* (:y flat) (:x on)) (* (:x flat) (:y on))))) thick))

(defun big-knot :float (:vec3 q)
	(strands (- q (vec3 0.0 knot_high 0.0)) knot_out knot_wide knot_thick 1.5))

;how far into a garden's middle a place is, 1 there, 0 where its hills begin,
;-1 at the corner of four, and how high its ground is
(defun yard-in :float (:vec3 q)
	(* 0.5 (+ (cos (* (:x q) turn)) (cos (* (:z q) turn)))))

(defun yard-ground :float (:vec3 q)
	(* 0.8 (- (:y q) yard_floor (* yard_hill (ease 0.0 1.0 (- (yard-in q)))))))

;a place by the rope that stands across the way out on the side it is nearer
;to, lying as a ring does, and that rope. How far over the wall between two
;gardens it is has a sign, as strands the one side a mirror of the other
;would never go round one another
(defun by-rope :vec3 (:vec3 q)
	(defq over (- (mod q world) (* world 0.5)) up (- (:y q) yard_floor))
	(if (< (abs (:x over)) (abs (:z over))) (vec3 (:z q) (:x over) up) (vec3 (:x q) (:z over) up)))

(defun rope :float (:vec3 q)
	(* 0.7 (strands (by-rope q) rope_out rope_wide rope_thick rope_turns)))

;which of the things a place is nearest to, and where that is from its middle,
;which is on the lines of the cells
(defun yard-way :float (:vec3 q)
	(mod (floor (+ (* (/ (atan2 (:z q) (:x q)) round) yard_ways) 0.5 yard_ways)) yard_ways))

(defun by-piece :vec3 (:vec3 q)
	(defq a (* (yard-way q) (/ round yard_ways)) at (* (floor (+ (/ (* (vec2 (cos a) (sin a)) yard_out) cell_line) 0.5)) cell_line))
	(- q (vec3 (:x at) yard_high (:y at))))

;the ball made four ways, a quarter of it each, drawn apart: smooth, in cut
;faces, in voxels, and in whole cells. Which quarter a place is in, 0 to 3
(defconst quarter_gap 4.0 gem_edge 0.7071 gem_corner 0.5774)
(defun quarter-of :int (:vec3 s)
	(logior (if (< (:x s) 0.0) 2 0) (if (< (:z s) 0.0) 1 0)))

(defun four-ways :float (:vec3 s)
	(defq way (quarter-of s) from (- s (* quarter_gap (vec3 (if (< (:x s) 0.0) -1.0 1.0) 0.0 (if (< (:z s) 0.0) -1.0 1.0))))
		off (cond
			((= way 1)
				(defq a (abs from))
				(- (max (max (:x a) (max (:y a) (:z a))) (max (* gem_edge (max (+ (:x a) (:y a)) (max (+ (:y a) (:z a)) (+ (:x a) (:z a))))) (* gem_corner (+ (:x a) (:y a) (:z a))))) yard_big -2.0))
			((= way 3) (ball (* (+ (floor (/ from cell_line)) 0.5) cell_line) yard_big))
			(:t (ball from yard_big))))
	(max off (- quarter_gap (min (abs (:x s)) (abs (:z s))))))

;a sheet that parts all of a ball in two and never meets itself, how fast it
;goes round, and how thick it is of what it goes by
(defconst sheet_turn 0.3 sheet_half 0.55 sheet_steep 0.42)
(defun sheet-side :float (:vec3 s)
	(defq a (* s sheet_turn))
	(+ (* (sin (:x a)) (cos (:y a))) (* (sin (:y a)) (cos (:z a))) (* (sin (:z a)) (cos (:x a)))))

;drops that run together
(defconst drops_melt 9.0)
(defun drops :float (:vec3 s)
	(defq d (melt (ball s 13.0) (ball (- s (vec3 14.0 9.0 4.0)) 9.0) drops_melt))
	(setq d (melt d (ball (- s (vec3 -12.0 12.0 -6.0)) 8.0) drops_melt) d (melt d (ball (- s (vec3 3.0 -17.0 8.0)) 8.0) drops_melt))
	(setq d (melt d (ball (- s (vec3 -10.0 -8.0 13.0)) 7.0) drops_melt))
	(melt d (ball (- s (vec3 10.0 -4.0 -15.0)) 8.0) drops_melt))

;a square post, turned more the higher it goes, and round at its edges
(defconst twist_by 0.06 twist_half 9.0 twist_edge 4.0 twist_high 34.0)
(defun twisted :float (:vec3 s)
	(defq a (* (:y s) twist_by) on (vec2 (cos a) (sin a)) at (abs (vec2 (dot (:xz s) on) (- (* (:z s) (:x on)) (* (:x s) (:y on))))))
	(max (* 0.8 (- (length (max (- at twist_half) (vec2 0.0))) twist_edge)) (- (abs (:y s)) twist_high)))

;balls in one another, each with a way in from six sides, the inner one
;turned half round, and a light in the middle
(defconst nest_thick 2.5 nest_in 17.0 nest_core 8.0)
(defun shell-in :float (:vec3 s :float big way_in)
	(max (- (abs (- (length s) big)) nest_thick) (- way_in (min (length (:xz s)) (min (length (:xy s)) (length (:yz s)))))))

(defun nest-inner :float (:vec3 s)
	(shell-in (vec3 (* gem_edge (+ (:x s) (:z s))) (:y s) (* gem_edge (- (:z s) (:x s)))) nest_in 9.0))

;a band with a half turn in it, so it has the one side: how far across it a
;place is and how far off it
(defconst band_out 20.0 band_half 8.0 band_thick 2.4)
(defun band-at :vec2 (:vec3 s)
	(defq a (* 0.5 (atan2 (:z s) (:x s))) flat (vec2 (- (length (:xz s)) band_out) (:y s)))
	(vec2 (+ (* (:x flat) (cos a)) (* (:y flat) (sin a))) (- (* (:y flat) (cos a)) (* (:x flat) (sin a)))))

(defun band-of :float (:vec3 s)
	(defq at (band-at s))
	(- (length (vec2 (max 0.0 (- (abs (:x at)) band_half)) (:y at))) band_thick))

;a cube with a ninth of each side let through it, and of each of the 27 of it
;the same, and again; with a bite out of it, and a ball in that
(defconst sponge_side 54.0 bite_at (vec3 14.0 16.0 27.0) bite_big 22.0 bite_ball 13.0)
(defun sponge :float (:vec3 s)
	(defq d (crate s (vec3 (* 0.5 sponge_side))) side sponge_side)
	(for (n 0 3)
		(defq e (- (abs (- (mod (+ s (* 0.5 sponge_side)) side) (* 0.5 side))) (/ side 6.0)))
		(setq d (max d (- (min (max (:x e) (:y e)) (min (max (:y e) (:z e)) (max (:z e) (:x e)))))) side (/ side 3.0)))
	(max d (- bite_big (length (- s bite_at)))))

;a bubble with a knot in it
(defconst bubble_half 1.5)
(defun in-bubble :float (:vec3 s)
	(strands s 12.0 5.0 3.0 1.5))

(defun piece-at :float (:vec3 s :int which)
	(cond
		((= which +vox_piece_of_ways) (four-ways s))
		((= which +vox_piece_of_sheet) (max (ball s yard_big) (/ (- (abs (sheet-side s)) sheet_half) sheet_steep)))
		((= which +vox_piece_of_drops) (drops s))
		((= which +vox_piece_of_twist) (twisted s))
		((= which +vox_piece_of_nest) (min (ball s nest_core) (min (shell-in s yard_big 14.0) (nest-inner s))))
		((= which +vox_piece_of_band) (band-of s))
		((= which +vox_piece_of_sponge) (min (sponge s) (ball (- s bite_at) bite_ball)))
		(:t (min (- (abs (ball s yard_big)) bubble_half) (in-bubble s)))))

;the pool's water and its rim, and what is let into the ground for it
(defun pond-water :float (:vec3 q)
	(defq out (length (:xz q)))
	(max (- out pond) (- (:y q) pond_top (* pond_wave (sin (* pond_waves out)) (- 1.0 (ease (* 0.7 pond) pond out))))))

(defun pond-edge :float (:vec3 q)
	(ring (- q (vec3 0.0 yard_floor 0.0)) pond pond_rim))

(defun garden :float (:vec3 p)
	(defq q (- p yard) s (by-piece q) which (int (yard-way q)) out (length (:xz q))
		d (max (yard-ground q) (- (max (- out pond) (- pond_bed (:y q))))))
	(setq d (melt d (max (- (length (:xz s)) foot_wide) (- (:y q) foot_top)) foot_melt) d (melt d (rope q) rope_melt))
	(min (min d (piece-at s which)) (min (big-knot q) (min (pond-water q) (pond-edge q)))))

;what the eight are of
(defun piece-of :int (:vec3 s :int which)
	(cond
		((= which +vox_piece_of_ways)
			(defq way (quarter-of s))
			(cond ((= way 0) +vox_mat_gold) ((= way 1) +vox_mat_blue) ((= way 2) +vox_mat_red) (:t +vox_mat_white)))
		((= which +vox_piece_of_sheet) (if (> (sheet-side s) 0.0) +vox_mat_copper +vox_mat_jade))
		((= which +vox_piece_of_drops) +vox_mat_chrome)
		((= which +vox_piece_of_twist) +vox_mat_stone_blue)
		((= which +vox_piece_of_nest) (cond ((< (ball s nest_core) yard_near) +vox_mat_lit) ((< (nest-inner s) yard_near) +vox_mat_gold) (:t +vox_mat_stone_white)))
		((= which +vox_piece_of_band) (if (> (abs (:x (band-at s))) (- band_half 0.5)) +vox_mat_gold +vox_mat_lacquer))
		((= which +vox_piece_of_sponge) (if (< (ball (- s bite_at) bite_ball) yard_near) +vox_mat_red +vox_mat_brass))
		(:t (if (< (in-bubble s) yard_near) +vox_mat_gold +vox_mat_pane))))

(defun garden-of :int (:vec3 p)
	(defq q (- p yard) s (by-piece q) which (int (yard-way q)) out (length (:xz q)))
	(cond
		((< (min (big-knot q) (pond-edge q)) yard_near) +vox_mat_gold)
		((< (piece-at s which) yard_near) (piece-of s which))
		((and (< out pond) (< (:y q) yard_floor)) +vox_mat_water)
		((< (rope q) yard_near) +vox_mat_stone_cream)
		((and (< (length (:xz s)) (+ foot_wide 10.0)) (> (:y q) (+ yard_floor cell_line))) +vox_mat_stone_white)
		((< (yard-in q) (* yard_ragged (- (ragged p) 0.5))) (if (> (yard-ground (+ q (vec3 0.0 (+ 3.0 (* 3.0 (ragged p))) 0.0))) 0.0) +vox_mat_grass +vox_mat_earth))
		;its floor in squares of 4 cells
		((< (fract (* 0.5 (+ (floor (/ (:x p) 16.0)) (floor (/ (:z p) 16.0))))) 0.25) +vox_mat_lacquer)
		(:t +vox_mat_stone_cream)))

;only two of the ball's quarters are not smooth, and one is cut, and nor is the sponge
(defun garden-manner :int (:vec3 p)
	(defq q (- p yard) s (by-piece q) which (int (yard-way q)))
	(if (< (abs (:y s)) (+ yard_big cell_line))
		(cond
			((and (= which +vox_piece_of_ways) (< (length (:xz s)) (* 1.5 yard_big)))
				(defq way (quarter-of s))
				(return (cond ((= way 0) +vox_is_smooth) ((= way 1) +vox_is_cut) (:t 0))))
			((and (= which +vox_piece_of_sponge) (< (length (:xz s)) (* 1.5 yard_big)) (> (length (- s bite_at)) (+ bite_ball cell_line))) (return 0))))
	+vox_is_smooth)

(defun field :float (:vec3 at :int scene)
	(defq p (/ at fine))
	(* fine (cond
		((= scene +vox_scene_isles) (isles p))
		((= scene +vox_scene_clock) (clock p))
		((= scene +vox_scene_towers) (towers (city-at p)))
		((= scene +vox_scene_castle) (castle p))
		((= scene +vox_scene_halls) (halls p))
		((= scene +vox_scene_station) (station p))
		((= scene +vox_scene_chapel) (chapel-at p))
		((= scene +vox_scene_works) (works p))
		((= scene +vox_scene_garden) (garden p))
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
		((= scene +vox_scene_chapel) (chapel-of p))
		((= scene +vox_scene_works) (works-of p))
		((= scene +vox_scene_garden) (garden-of p))
		((= scene +vox_scene_clock) (clock-of p))
		((= scene +vox_scene_castle) (castle-of p))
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

;does a world say what a place is of by where it is alone, so a voxel or two out
;of what is there it says the same: a line between two colours that is square to
;the voxels is then drawn as it is. The rest, that are built, say it by which
;thing it is in, a floor or what stands on it, and out of the solid that is nothing
(defun by-place :bool (:int scene)
	(or (= scene +vox_scene_isles) (= scene +vox_scene_shapes)))

;is what is at a place smooth, a bit of +vox_is: what has corners to it, the
;towers and the cubes, is not
(defun manner :int (:vec3 at :int scene)
	(if (= scene +vox_scene_towers) (return 0))
	(if (= scene +vox_scene_works) (return (works-manner (/ (+ at (* 0.5 (float +vox_cell))) fine))))
	(if (= scene +vox_scene_clock) (return (clock-manner (/ (+ at (* 0.5 (float +vox_cell))) fine))))
	(if (= scene +vox_scene_castle) (return (castle-manner (/ (+ at (* 0.5 (float +vox_cell))) fine))))
	(if (= scene +vox_scene_garden) (return (garden-manner (/ (+ at (* 0.5 (float +vox_cell))) fine))))
	(if (= scene +vox_scene_chapel)
		(return (chapel-manner (- (/ (+ at (* 0.5 (float +vox_cell))) fine) church))))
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
(defun way-by :vec4 (:vec3 at :int scene :float near_by)
	(defq slope (* (/ 0.5 near_by) (vec3
			(- (field (+ at (vec3 near_by 0.0 0.0)) scene) (field (- at (vec3 near_by 0.0 0.0)) scene))
			(- (field (+ at (vec3 0.0 near_by 0.0)) scene) (field (- at (vec3 0.0 near_by 0.0)) scene))
			(- (field (+ at (vec3 0.0 0.0 near_by)) scene) (field (- at (vec3 0.0 0.0 near_by)) scene))))
		steep (length slope))
	(vec4 (if (> steep 0.0001) (/ slope steep) (vec3 0.0 1.0 0.0)) (/ (field at scene) (max steep 0.0001))))

;the way out by how it is a voxel to each side
(defun way-off :vec4 (:vec3 at :int scene)
	(way-by at scene 1.0))

;the same on what is faceted, of the one face of it that is nearest: looked at
;from so near that no edge is between, and from a little off the middle, as an
;edge may go right through that
(defconst facet_near 0.0625 facet_aside (vec3 0.37 0.11 0.23))
(defun way-faced :vec4 (:vec3 at :int scene)
	(defq lean (way-by (+ at facet_aside) scene facet_near))
	(vec4 (:xyz lean) (- (:w lean) (dot (:xyz lean) facet_aside))))
