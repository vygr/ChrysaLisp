;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the worlds: is a place in what is solid, below 0, and what is a
; voxel there of. All of a world is the same a cube on, any way, as it is
; made of waves and things that fit the cube. A place is given in voxels,
; and what a world is made by has steps of its own, +vox_fine voxels each.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./names.inc")

;voxels to a step of what a world is made by, how many steps the cube is
;each way, and once round it
(defconst fine (float +vox_fine) world (/ (float +vox_side) fine) turn "0.012271846303085")

;a number for a square of so many, the same a cube on, 0 to 1
(defun chance-at :float (:vec2 at :float many)
	(lattice2 (mod at many)))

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

;a tower at a place: how far off its sides, then its windows, below 0 in
;one, how tall it is, and a chance of its own
(defun tower-at :vec4 (:vec3 p)
	(defq many 16.0 wide 32.0 at (floor (/ (:xz p) wide)) in (- (:xz p) (* (+ at 0.5) wide))
		;so many whole floors of 6
		tall (+ 30.0 (* 6.0 (floor (* 55.0 (pow (chance-at at many) 2.2))))) half (+ 8.0 (floor (* 6.0 (chance-at (+ at 5.0) many))))
		out (abs in) side (- (max (:x out) (:y out)) half) along (if (> (:x out) (:y out)) (:y in) (:x in))
		;its windows, a step deep, by how far along the wall, none at a corner
		sill (max (- 0.5 (mod (:y p) 6.0)) (- (mod (:y p) 6.0) 3.5))
		pane (max sill (max (- (mod (+ along 65.25) 4.0) 2.5) (- (abs along) (- half 1.5)))))
	(vec4 side pane tall (chance-at (+ at 9.0) many)))

;is there a pool on the roof of a tower, by its own chance, and how far a
;place is out of it, below 0 in it: as wide as the roof is within its edge
(defconst pool_edge 2.5 pool_deep 1.0)

(defun pooled :bool (:float chance)
	(< (fract (* chance 7.0)) 0.45))

(defun pool :float (:vec3 p :vec4 of)
	(max (+ (:x of) pool_edge) (- (:z of) pool_deep (:y p))))

(defun towers :float (:vec3 p)
	(defq of (tower-at p) d (max (- (:y p) (:z of)) (max (:x of) (min (+ (:x of) 1.0) (- (:y of))))))
	(if (pooled (:w of)) (setq d (max d (- (pool p of)))))
	(min (- (:y p) 6.0) d))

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

;a box, half as big as size each way
(defun crate :float (:vec3 p size)
	(defq q (- (abs p) size))
	(+ (length (max q 0.0)) (min (max (:x q) (max (:y q) (:z q))) 0.0)))

;one and another melted together, k voxels about where they meet
(defun melt :float (:float a b k)
	(defq h (clamp (+ 0.5 (/ (* 0.5 (- b a)) k)) 0.0 1.0))
	(- (mix b a h) (* k h (- 1.0 h))))

;which shape is in each eighth of a half of the cube, a +vox_shape
(defun shape-kind :int (:vec3 p)
	(int (min (* (lattice3 (mod (floor (/ p 128.0)) 4.0)) (float +vox_shape_size)) (- (float +vox_shape_size) 1.0))))

;the shapes that fields are tried with, one to each, some on their side
(defun shapes :float (:vec3 p)
	(defq kind (shape-kind p) q (near-one p 128.0) s (if (> (lattice3 (mod (+ (floor (/ p 128.0)) 7.0) 4.0)) 0.5) (:xzy q) q))
	(cond
		((= kind +vox_shape_ball) (ball s 34.0))
		((= kind +vox_shape_ring) (ring s 32.0 11.0))
		((= kind +vox_shape_cube) (crate s (vec3 28.0)))
		((= kind +vox_shape_cut) (max (crate s (vec3 30.0)) (- (ball s 38.0))))
		(:t (melt (ball (- s (vec3 0.0 14.0 0.0)) 22.0) (ring (+ s (vec3 0.0 14.0 0.0)) 30.0 9.0) 16.0))))

;halls round wells that are open to the sky, three storeys of them, and over
;their roof domes, and a tower between each four wells: how wide a bay is and how high a storey, where its
;vault springs from and how wide that is, how far round a well is, how high
;a floor is, and the roof
(defconst bay 64.0 storey 128.0 spring 74.0 arch 27.0 well 52.0 floor_high 8.0 roof 392.0 rail_high 21.0 posts 24.0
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
	tower_wide 10.0 tower_foot 14.0 balcony 452.0 lantern_low 456.0 lantern_high 468.0 lantern_posts 6.0 cap_high 482.0 cap 14.0 tip 505.0)

;how far a place is from the middle of the nearest well
(defun from-well :float (:vec2 at)
	(length (- (mod at 256.0) 128.0)))

;how far round a middle a place is from the nearest of so many posts:
;what is thinner than two blocks is lost between them, so they are few and stout
(defun to-post :float (:vec2 at :float around many)
	(* (- 0.5 (abs (- (fract (* (atan2 (:y at) (:x at)) many "0.15915494")) 0.5))) (/ (* around "6.2831853") many)))

;is the bay of a place a whole one, clear of a well
(defun whole-bay :bool (:vec2 at)
	(> (from-well (* (+ (floor (/ at bay)) 0.5) bay)) 80.0))

;how far a place is from the middle of the pillar nearest to it
(defun pillar :float (:vec3 p)
	(length (:xz (near-one (+ p (* 0.5 bay)) bay))))

;where a place is from the middle of the nearest tower, flat, and a tower
(defun by-tower :vec2 (:vec2 at)
	(- (mod (+ at 128.0) 256.0) 128.0))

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
			(max (- (length (vec2 (- around well) (to-post (- (mod (:xz p) 256.0) 128.0) around posts))) 2.2) (max (- h rail_high) (- floor_high h)))))))
	(setq d (max d (- (:y p) (if (< around (+ well 4.0)) (+ dome_high rail_high 3.0) roof))))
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
				((or (< (:y p) (+ roof floor_high)) (> (:y p) (+ cap_high 14.0)) (< (abs (- (:y p) balcony)) 4.0)) +vox_mat_gold)
				((or (< (abs (- (:y p) 422.0)) 2.0) (< (abs (- (:y p) lantern_high 2.0)) 2.0)) +vox_mat_gold)
				((> (:y p) lantern_high) +vox_mat_copper)
				((and (> (:y p) lantern_low) (< (length (by-tower (:xz p))) 5.0)) +vox_mat_lit)
				(:t +vox_mat_stone_white)))
		((> (:y p) roof) (if (< around (+ well 4.0)) +vox_mat_gold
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

;a station in space, all there is of its world, its middle at hub: a ring
;that is walked in, square, with windows all along it, four spokes to it, a
;garden under a dome of glass, and under that a spindle with its dock and its
;wings. All of it that is flat is square to the cube and in whole cells, so
;it is as sharp as a voxel is. How far out the ring is, how far under the
;middle the floors are, the dome's size and how high its middle is, and how
;far apart the ribs are, a window between each two
(defconst hub (vec3 256.0 288.0 256.0) ring_out 208.0 deck 16.0 glass_out 75.0 glass_low 8.0 wing_low 94.0 ribs 64.0
	;how far a rib is to each side, and a window
	rib_half 4.0 pane_half 20.0)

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

;the wings: a place is by how far under the middle, and out along them
(defun wing :float (:vec3 q)
	(max (- (abs (+ (:y q) wing_low)) 2.0) (max (- (abs (:z q)) 44.0) (max (- 48.0 (abs (:x q))) (- (abs (:x q)) 212.0)))))

;boxes of moss along the ring's middle, one between each two ribs
(defun hedge :float (:vec2 tube :float run)
	(max (plate (+ tube (vec2 0.0 10.0)) (vec2 4.0 6.0)) (max (- (abs (beat run ribs)) 12.0) (max (- 40.0 run) (- run 150.0)))))

;the panes that are flat, in the middle of their walls
(defun flat-glass :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) tube (vec2 (- out ring_out) (:y q)))
	(min (max (- (abs (- (abs (:x tube)) 18.0)) 1.0) (ring-window tube run)) (max (- (abs (- run 14.0)) 1.0) (spoke-window (:y q) out))))

;the dome's glass, clear of the outside of what holds it, none of it in the
;spokes
(defun dome-glass :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) in (- (length (+ q (vec3 0.0 glass_low 0.0))) glass_out 5.0))
	(max (max (- (abs in) 1.0) (- (- glass_low) (:y q))) (- (max (- run 16.0) (- (:y q) 12.0)))))

;what is flat of the station
(defun station-flat :float (:vec3 q)
	(defq out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) y (:y q) around (length (:xz q))
		;the ring, by how far it is over its middle, and a spoke
		tube (vec2 (- out ring_out) y) spoke (vec2 run (+ y 4.0)) wall (abs (:x tube))
		rib (- (abs (beat (- run (* 0.5 ribs)) ribs)) rib_half) spoke_rib (- (abs (beat (- out (* 0.5 ribs)) ribs)) rib_half)
		shell (min (min (plate tube (vec2 20.0)) (max (plate tube (vec2 24.0)) rib))
			(min (max (min (plate spoke (vec2 16.0)) (max (plate spoke (vec2 20.0)) spoke_rib)) (max (- 64.0 out) (- out 190.0)))
				(max (- out 84.0) (- (abs (+ y 16.0)) 8.0))))
		;the room in it all: the ring's, but for its arches, the spokes', and
		;the garden's, up through its roof under the dome
		archway (max rib (- (max (- wall 12.0) (- y 12.0))))
		room (min (max (plate tube (vec2 16.0)) (- archway))
			(min (max (plate spoke (vec2 12.0)) (max (- 56.0 out) (- out 196.0)))
				(max (- (- deck) y) (min (max (- out 80.0) (+ y 12.0)) (- around 73.0))))))
	(setq room (min room (min (max (ring-window tube run) (max (- 14.0 wall) (- wall 26.0)))
		(max (spoke-window y out) (max (- 10.0 run) (- run 22.0))))))
	(defq d (min (max shell (- room)) (min (flat-glass q) (hedge tube run))))
	;the pool's rim, a post to each corner of it, what is stepped under the garden, the wings and their spar
	(setq d (min d (max (max (- out 20.0) (- 16.0 out)) (- (abs (+ y 14.0)) 2.0))))
	(setq d (min d (max (plate (- (abs (:xz q)) 18.0) (vec2 1.0)) (- (abs (+ y 10.0)) 2.0))))
	(setq d (min d (min (max (- out 56.0) (- (abs (+ y 30.0)) 6.0)) (max (- out 36.0) (- (abs (+ y 42.0)) 6.0)))))
	(min d (min (wing q) (max (plate (vec2 (:z q) (+ y wing_low)) (vec2 4.0 6.0)) (- (abs (:x q)) 216.0)))))

;how far round it a place is, 0 to 1
(defun around-at :float (:vec3 q)
	(+ (* (atan2 (:z q) (:x q)) "0.15915494") 0.5))

;the tree nearest to a place of the garden, from the middle of its crown
(defun tree-at :vec3 (:vec3 q)
	(defq turned (* (- (fract (* (around-at q) 8.0)) 0.5) "0.785398") out (length (:xz q)))
	(vec3 (- (* out (cos turned)) 48.0) (- (:y q) 4.0) (* out (sin turned))))

(defun crown :float (:vec3 t)
	(+ (- (length t) 11.0) (* 0.6 (sin (* 0.9 (:x t))) (sin (* 0.8 (:y t))) (sin (* 0.9 (:z t))))))

;what holds the dome's glass: tubes up it and round it, the last a cap
(defun dome-frame :float (:vec3 q)
	(defq out (length (:xz q)) up (+ (:y q) glass_low) in (- (length (vec2 out up)) glass_out)
		to_rib (* (- (abs (- (fract (* (around-at q) 16.0)) 0.5)) 0.5) out "0.392699")
		to_ring (* (- (abs (- (fract (* (atan2 up out) 3.1831)) 0.5)) 0.5) 23.5)
		run (min (abs (:x q)) (abs (:z q))))
	(max (max (min (- (min (length (vec2 to_rib in)) (length (vec2 to_ring in))) 2.6) (max (- (abs in) 2.6) (- out 14.0))) (- up))
		(- (max (- run 16.0) (- (:y q) 12.0)))))

;what is round of it: the dome, its trees, and the spindle and its dock
(defun station-round :float (:vec3 q)
	(defq out (length (:xz q)) y (:y q) tree (tree-at q) run (min (abs (:x q)) (abs (:z q))))
	(min (min (min (dome-frame q) (dome-glass q)) (min (max (- (length (:xz tree)) 2.2) (max (:y tree) (- (+ y deck 1.0)))) (crown tree)))
		(min (min (max (- out 13.0) (max (- -150.0 y) (+ y 40.0))) (- (length (+ q (vec3 0.0 150.0 0.0))) 19.0))
			(min (- (length (vec2 (- out 32.0) (+ y 125.0))) 6.0) (max (- (length (vec2 run (+ y 125.0))) 3.5) (- out 32.0))))))

(defun station :float (:vec3 p)
	(defq q (- p hub))
	(min (station-flat q) (station-round q)))

;what a voxel of the station is of
(defun station-of :int (:vec3 p)
	(defq q (- p hub) out (max (abs (:x q)) (abs (:z q))) run (min (abs (:x q)) (abs (:z q))) y (:y q) around (length (:xz q))
		tube (vec2 (- out ring_out) y) wall (abs (:x tube)) tree (tree-at q))
	(cond
		;under it: the wings, glass in a frame, the dock and the spindle
		((and (< (wing q) 0.0) (> (abs (:z q)) 4.0))
			;a line of it a cell wide, each five cells
			(if (or (< (mod (- (abs (:x q)) 48.0) 20.0) 4.0) (> (mod (- (abs (:z q)) 4.0) 20.0) 16.0)) +vox_mat_gold +vox_mat_glass))
		((< y -20.0) (cond
			((< (length (vec2 (- around 32.0) (+ y 125.0))) 7.5) +vox_mat_red)
			((< y -134.0) +vox_mat_copper)
			((and (< y -36.0) (> y -48.0)) +vox_mat_panel_dark)
			(:t +vox_mat_panel)))
		((< (dome-frame q) 0.6) +vox_mat_panel_dark)
		((< (min (flat-glass q) (dome-glass q)) 0.25) +vox_mat_pane)
		;the garden
		((or (< around 73.0) (and (< out 80.0) (< y (- deck))))
			(cond
				((and (< out 16.0) (< y (- deck))) +vox_mat_water)
				((and (< out 20.0) (> y (- deck))) (if (< y -12.0) +vox_mat_white +vox_mat_panel_dark))
				((< (crown tree) 1.0) (if (> (:y tree) 3.0) +vox_mat_grass +vox_mat_moss))
				((> y (- deck)) +vox_mat_earth)
				((or (< run 8.0) (< out 24.0)) +vox_mat_plaster)
				(:t +vox_mat_grass)))
		;in the ring: the boxes, the floor, a line of light over it, and
		;in each arch, and in each corner, a plate that a lamp is set in
		((< (hedge tube run) 0.0) (if (> y -12.0) +vox_mat_moss +vox_mat_white))
		((and (< y (- deck)) (< wall 16.0)) (if (< wall 8.0) +vox_mat_panel_dark +vox_mat_panel))
		((and (> y 12.0) (< wall 4.0)) (if (or (< y deck) (> run 184.0)) +vox_mat_panel_dark +vox_mat_lit))
		;round each window, and the ribs outside
		((and (> wall 16.0) (< wall 20.0) (< (ring-window tube run) 4.0)) +vox_mat_panel_dark)
		((and (> out 180.0) (> (plate tube (vec2 20.0)) 0.0)) +vox_mat_panel_dark)
		((and (< out 180.0) (> out 84.0) (or (< (spoke-window y out) 4.0) (> (plate (vec2 run (+ y 4.0)) (vec2 16.0)) 0.0))) +vox_mat_panel_dark)
		(:t +vox_mat_panel)))

(defun field :float (:vec3 at :int scene)
	(defq p (/ at fine))
	(* fine (cond
		((= scene +vox_scene_isles) (isles p))
		((= scene +vox_scene_caves) (caves p))
		((= scene +vox_scene_towers) (towers p))
		((= scene +vox_scene_noise) (lumps p))
		((= scene +vox_scene_halls) (halls p))
		((= scene +vox_scene_station) (station p))
		(:t (shapes p)))))

;how ragged the edge of a layer is, 0 to 1 a voxel
(defun ragged :float (:vec3 p)
	(lattice3 (mod (floor (* p fine)) (float +vox_side))))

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
			(defq kind (shape-kind p) q (near-one p 128.0) pick (lattice3 (mod (+ (floor (/ p 128.0)) 13.0) 17.0)))
			(cond
				;a ball in chequers, mirrors with a line round each, and one of slats
				((= kind +vox_shape_ball) (cond
					((< pick 0.4) (if (< (mod (+ (floor (/ (:x p) 8.0)) (floor (/ (:y p) 8.0)) (floor (/ (:z p) 8.0))) 2.0) 0.5) +vox_mat_red +vox_mat_white))
					((< pick 0.65) +vox_mat_chrome)
					((< pick 0.8) +vox_mat_copper)
					(:t +vox_mat_lacquer)))
				((= kind +vox_shape_ring) (cond ((< pick 0.4) +vox_mat_gold) ((< pick 0.7) +vox_mat_chrome) (:t +vox_mat_copper)))
				((= kind +vox_shape_cube) (defq line (mod (+ (abs q) 7.0) 14.0))
					(if (> (+ (if (< (:x line) 1.0) 1.0 0.0) (if (< (:y line) 1.0) 1.0 0.0) (if (< (:z line) 1.0) 1.0 0.0)) 0.5) +vox_mat_white +vox_mat_blue))
				((= kind +vox_shape_cut) (if (< (mod (:y p) 8.0) 4.0) +vox_mat_none +vox_mat_white)) (:t +vox_mat_jade)))
		((< (:y p) 8.0) +vox_mat_dark)
		(:t (defq of (tower-at p) c (:w of))
			(cond
				;the water, a pool's floor, its edge, and the windows
				((and (pooled c) (< (:x of) (- pool_edge)) (> (:y p) (- (:z of) pool_deep 2.0))) +vox_mat_water)
				((and (pooled c) (> (:y p) (- (:z of) pool_deep))) +vox_mat_white)
				((and (< (:y of) 0.0) (> (:x of) -2.5) (< (:y p) (:z of)))
					;some of them lit, a whole window each
					(if (< (lattice3 (floor (/ (+ p (vec3 1.25 0.0 1.25)) (vec3 4.0 6.0 4.0)))) 0.22) +vox_mat_lit +vox_mat_glass))
				((< c 0.35) +vox_mat_white) ((< c 0.6) +vox_mat_sand) ((< c 0.8) +vox_mat_blue) (:t +vox_mat_red)))))

;is what is at a place smooth, a bit of +vox_is: what has corners to it, the
;towers and the cubes, is not
(defun manner :int (:vec3 at :int scene)
	(if (= scene +vox_scene_towers) (return 0))
	(when (= scene +vox_scene_station)
		(defq q (- (/ (+ at (* 0.5 (float +vox_cell))) fine) hub))
		(return (if (< (station-round q) (station-flat q)) +vox_is_smooth 0)))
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
