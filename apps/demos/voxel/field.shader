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

;halls round wells that are open to the sky, two storeys of them and the
;rest of the cube air: how wide a bay is and how high a storey, where its
;vault springs from and how wide that is, how far round a well is, how high
;a floor is, and the roof
(defconst bay 64.0 storey 128.0 spring 74.0 arch 27.0 well 52.0 floor_high 6.0 roof 262.0 rail_high 14.0
	;the domes: how high their middles are, how big, how thick, and the eye
	;in the top of one
	dome_high 256.0 dome 25.0 dome_thick 3.0 dome_eye 7.0)

;how far a place is from the middle of the nearest well
(defun from-well :float (:vec2 at)
	(length (- (mod at 256.0) 128.0)))

;is the bay of a place a whole one, clear of a well
(defun whole-bay :bool (:vec2 at)
	(> (from-well (* (+ (floor (/ at bay)) 0.5) bay)) 80.0))

;how far a place is from the middle of the pillar nearest to it
(defun pillar :float (:vec3 p)
	(length (:xz (near-one (+ p (* 0.5 bay)) bay))))

(defun halls :float (:vec3 p)
	(defq h (mod (:y p) storey) q (near-one p bay) around (from-well (:xz p)) up (max 0.0 (- h spring))
		;the vault, two barrels across each other, and pillars that spread to it
		d (max (- spring h) (- arch (min (length (vec2 (:x q) up)) (length (vec2 (:z q) up)))))
		wide (+ 4.5 (* 4.0 (ease (- spring 18.0) (+ spring 6.0) h)) (* 1.5 (- 1.0 (ease floor_high (+ floor_high 5.0) h)))))
	(setq d (min d (min (- h floor_high) (max (- (pillar p) wide) (- h (+ spring 12.0))))))
	;the wells go down to a pool, with a rim round each and a rail above
	(setq d (min (max d (min (- well around) (- (:y p) 3.0))) (- (length (vec2 (- around well) (- h floor_high))) 2.2)))
	(if (> (:y p) storey)
		(setq d (min d (min (- (length (vec2 (- around well 2.0) (- h rail_high))) 1.7)
			(max (- (abs (- around well 2.0)) 0.7) (max (- h rail_high) (- (abs (- (fract (* (atan2 (- (mod (:z p) 256.0) 128.0) (- (mod (:x p) 256.0) 128.0)) 10.1859)) 0.5)) 0.16)))))))
	(setq d (max d (- (:y p) (if (< around (+ well 4.0)) (+ dome_high rail_high 3.0) roof))))
	;a dome over each whole bay, and the way up into it
	(when (and (whole-bay (:xz p)) (> (:y p) (+ storey spring)))
		(defq flat_off (length (:xz q)) out (- (length (vec3 (:x q) (- (:y p) dome_high) (:z q))) dome))
		(setq d (min (max d (- (- dome 4.0) flat_off)) (max (max (max out (- (- out) dome_thick)) (- dome_high (:y p))) (- dome_eye flat_off)))))
	d)

;what a voxel of the halls is of
(defun hall-of :int (:vec3 p)
	(defq h (mod (:y p) storey) q (abs (near-one p bay)) around (from-well (:xz p)) post_off (pillar p))
	(cond
		((and (< (:y p) 4.0) (< around well)) +vox_mat_water)
		((> (:y p) (+ roof 1.0)) (if (< around (+ well 4.0)) +vox_mat_gold
			(if (> (length (vec3 (:x q) (- (:y p) dome_high) (:z q))) (- dome 1.0)) +vox_mat_copper +vox_mat_plaster)))
		((and (< (abs (- around well 1.0)) 4.0) (> h (- floor_high 2.5)) (< h (+ rail_high 3.0)) (or (> h (+ floor_high 0.5)) (< around (+ well 2.5)))) +vox_mat_gold)
		;the floor, in chequers, and a line round each bay
		((< h (+ floor_high 0.5)) (if (> (max (:x q) (:z q)) (- (* 0.5 bay) 1.0)) +vox_mat_gold
			(if (< (mod (+ (floor (/ (:x p) 8.0)) (floor (/ (:z p) 8.0))) 2.0) 0.5) +vox_mat_marble +vox_mat_plaster)))
		((and (< post_off 9.0) (< h (+ spring 4.0)))
			(if (or (< h (+ floor_high 4.0)) (and (> h (- spring 10.0)) (< h (- spring 7.0)))) +vox_mat_gold
				(if (< (:y p) storey) +vox_mat_sand +vox_mat_plaster)))
		;the vault, its ribs where the barrels meet
		((< (abs (- (:x q) (:z q))) 1.0) +vox_mat_gold)
		(:t +vox_mat_plaster)))

(defun field :float (:vec3 at :int scene)
	(defq p (/ at fine))
	(* fine (cond
		((= scene +vox_scene_isles) (isles p))
		((= scene +vox_scene_caves) (caves p))
		((= scene +vox_scene_towers) (towers p))
		((= scene +vox_scene_noise) (lumps p))
		((= scene +vox_scene_halls) (halls p))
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
