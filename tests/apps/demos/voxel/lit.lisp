(report-header "Voxel's shaders: each in every language a GPU is given, and what a place gives back of a light")

;its shaders are found by the folder as it runs
;stands on the files of apps/demos/voxel .shader
;assures apps/demos/voxel/lit apps/demos/voxel/march apps/demos/voxel/layout apps/demos/voxel/given apps/demos/voxel/space apps/demos/voxel/marble_bake apps/demos/voxel/road_bake apps/demos/voxel/walls_bake apps/demos/voxel/wood_bake

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/grid.inc")

(defq vl_lit (shader-load (cat +vox_root "lit.shader")) vl_sky (shader-load (sk-file "sky_vertex")))
(assert-true "the frame's shader has a text for each" (every (# (every (const nempty?) (%0 vl_sky vl_lit)))
	(list shader-glsl-pair shader-msl-pair shader-spirv-pair)))
(assert-true "and so has each kernel" (every (lambda ((file &ignore))
		(defq program (shader-load (cat +vox_root file)))
		(and (nempty? (shader-msl-kernel program)) (nempty? (shader-spirv-kernel program))))
	vox_makers))
(assert-true "and each sheet it lays on, for the tool that makes it" (every (lambda (file)
		(defq program (shader-load (cat +vox_root file)))
		(every (# (every (const nempty?) (%0 vl_sky program))) (list shader-glsl-pair shader-msl-pair shader-spirv-pair)))
	'("marble_bake.shader" "road_bake.shader" "walls_bake.shader" "wood_bake.shader")))
(assert-list-eq "its pictures are the lamps, the table of what a colour is of after them, those of space, the panels of a hull, the veins of stone, walls, a road, and wood"
	'(lamps colours sky planet_map planet_info planet_cloud panels_bump marble_veins wall_sheet road_grain wood_grain)
	(map (const first) (shader-textures vl_lit)))
(assert-list-eq "its buffers are what falls in a world, then the world's, the tree first" '(nest_shapes nest_rows tree pool dist_table dist_pool lean_table lean_pool) (map (const first) (shader-buffers vl_lit)))
(assert-list-eq "and each is at its +vox_slot" (list +vox_slot_size +vox_slot_lamps +vox_slot_colours +vox_slot_sky +vox_slot_panels +vox_slot_road +vox_slot_wood)
	(cat (list (length (shader-textures vl_lit))) (map (# (find %0 (map (const first) (shader-textures vl_lit)))) '(lamps colours sky panels_bump road_grain wood_grain))))

;out of a world in space, a ray from its middle to a face and from a corner to the one across it, and none back out
(defq vl_out (shader-vp-func (shader-load (cat +vox_root "layout.shader")) 'way-out))
(assert-true "a ray in space goes to where it leaves the cube"
	(every (lambda ((from way far)) (< (abs (- (sk-call vl_out from way 1024.0 +vox_ends_all) far)) 0.5))
		'(((512.0 512.0 512.0) (1.0 0.0 0.0) 512.0) ((512.0 100.0 512.0) (0.0 -1.0 0.0) 100.0) ((0.0 0.0 0.0) (0.57735 0.57735 0.57735) 1773.6) ((1024.0 512.0 512.0) (1.0 0.0 0.0) 0.0))))

(assert-true "and out of one that only ends up and down by its top, however far along it that is"
	(< (abs (- (sk-call vl_out '(512.0 1000.0 512.0) '(0.8 0.6 0.0) 1024.0 +vox_ends_y) 40.0)) 0.1))
(assert-true "and never out of one that goes round every way" (> (sk-call vl_out '(512.0 512.0 512.0) '(1.0 0.0 0.0) 1024.0 0) 10000.0))

;what moves is where it is nearest the eye, by the ways the world goes round
(defq vl_round (shader-vp-func (shader-load (cat +vox_root "layout.shader")) 'round-to))
(assert-true "a place over the seam is by one that is near it, but the ways the world ends"
	(every (lambda ((at by which to)) (sk-near? to (sk-call vl_round at by 1024.0 which)))
		(list (list '(17.0 500.0 1000.0) '(1000.0 500.0 20.0) 0 '(1041.0 500.0 -24.0))
			(list '(17.0 500.0 1000.0) '(1000.0 500.0 20.0) +vox_ends_x '(17.0 500.0 -24.0))
			(list '(17.0 20.0 1000.0) '(1000.0 1500.0 20.0) +vox_ends_all '(17.0 20.0 1000.0))
			(list '(1041.0 500.0 30.0) '(1000.0 500.0 20.0) 0 '(1041.0 500.0 30.0)))))

;from out of it, a ray comes in by the wall it meets last, and one that misses has no way in before its way out
(defq vl_in (shader-vp-func (shader-load (cat +vox_root "layout.shader")) 'way-in))
(assert-true "a ray from out of a world comes in by a wall, and one from in it by none"
	(every (lambda ((from way far by))
			(bind '(in face) (sk-call vl_in from way 1024.0 +vox_ends_all))
			(and (< (abs (- in far)) 0.5) (= (n2i face) by)))
		(list (list '(-100.0 512.0 512.0) '(1.0 0.0 0.0) 100.0 +vox_face_x) (list '(512.0 1524.0 512.0) '(0.0 -1.0 0.0) 500.0 +vox_face_y)
			(list '(-300.0 512.0 -600.0) '(0.6 0.0 0.8) 750.0 +vox_face_z) (list '(512.0 512.0 512.0) '(1.0 0.0 0.0) 0.0 +vox_face_none))))
(assert-true "one that goes by it is out before it is in" (every (lambda ((from way))
		(>= (first (sk-call vl_in from way 1024.0 +vox_ends_all)) (sk-call vl_out from way 1024.0 +vox_ends_all)))
	'(((-100.0 512.0 512.0) (0.0 1.0 0.0)) ((-100.0 1500.0 512.0) (0.8 0.6 0.0)) ((-100.0 512.0 512.0) (-1.0 0.0 0.0)))))

;a lamp's bits say its shape: a ball, a lantern half a cell each way flat and one up, or a panel one each way flat and half up
(bind '(vl_from vl_edge) (map (# (shader-vp-func (shader-load (cat +vox_root "layout.shader")) %0)) '(lamp-from lamp-edge)))
(assert-true "a lantern is high, a panel is wide, and a ball is neither"
	(every (lambda ((lamp wide high))
			(every (lambda ((way half))
					(and (< (abs (- (sk-call vl_edge way lamp) half)) 0.01)
						;a way that is half as long, as among tall voxels, is twice as many of them
						(< (abs (- (sk-call vl_edge (map (# (* %0 0.5)) way) lamp) (* half 2.0))) 0.01)
						(< (abs (- (sk-call vl_from (map (# (* %0 20.0)) way) lamp) (- 20.0 half))) 0.01)))
				(list (list '(1.0 0.0 0.0) wide) (list '(0.0 -1.0 0.0) high) (list '(0.0 0.0 1.0) wide))))
		(list (list (logior +vox_lamp_small +vox_lamp_box) 4.0 8.0) (list (logior +vox_lamp_small +vox_lamp_box +vox_lamp_flat) 8.0 4.0)
			(list +vox_lamp_small (n2q +vox_lamp_least) (n2q +vox_lamp_least)))))

;what is on only by night, by how dark it is, those that come on first, in the middle and last
(defq vl_woken (shader-vp-func (shader-load (cat +vox_root "given.shader")) 'woken))
(assert-list-eq "none is on by day, some at dusk, and all by night" '((0 0 0) (1 0 0) (1 1 1))
	(map (lambda (dark) (map (# (n2i (vl_woken (n2d dark) (n2d %0)))) '(0.0 0.5 1.0))) '(0.0 0.3 1.0)))

;a place that looks up, red, a light over it, to its side and under it
(defq vl_back (shader-vp-func (shader-load (cat +vox_root "given.shader")) 'given-back) +vl_red ''(0.5 0.0 0.0) +vl_tint ''(1.0 1.0 1.0) +vl_up ''(0.0 1.0 0.0))
(defun vl-given (dir glance gloss)
	; (vl-given dir glance gloss) -> (fixed fixed fixed)
	(sk-call vl_back dir +vl_up glance +vl_red +vl_tint gloss))
(assert-true "all of its colour of a light over it" (sk-near? +vl_red (vl-given +vl_up '(1.0 0.0 0.0) 0.0)))
(assert-true "none of one along it, or under it" (every (# (sk-near? '(0.0 0.0 0.0) (vl-given %0 '(1.0 0.0 0.0) 0.0))) '((1.0 0.0 0.0) (0.0 -1.0 0.0))))
(assert-true "a glint where the eye's ray is mirrored to the light, none of what is matt"
	(and (> (second (vl-given +vl_up +vl_up 15.0)) 0.5) (= (second (vl-given +vl_up +vl_up 0.0)) 0.0)))
(assert-true "and none to speak of off that way" (< (second (vl-given +vl_up '(0.8 0.6 0.0) 15.0)) 0.01))
