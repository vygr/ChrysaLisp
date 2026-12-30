(report-header "Voxel's shaders: each in every language a GPU is given, and what a place gives back of a light")

;its shaders are found by the folder as it runs
;stands on the files of apps/demos/voxel .shader
;assures apps/demos/voxel/lit apps/demos/voxel/given apps/demos/voxel/space apps/demos/voxel/marble_bake apps/demos/voxel/road_bake apps/demos/voxel/walls_bake apps/demos/voxel/wood_bake

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/names.inc")

(defq +vox_root "apps/demos/voxel/" vl_lit (shader-load (cat +vox_root "lit.shader")) vl_sky (shader-load (sk-file "sky_vertex")))
(assert-true "the frame's shader has a text for each" (every (# (every (const nempty?) (%0 vl_sky vl_lit)))
	(list shader-glsl-pair shader-msl-pair shader-spirv-pair)))
(assert-true "and each sheet it lays on, for the tool that makes it" (every (lambda (file)
		(defq program (shader-load (cat +vox_root file)))
		(every (# (every (const nempty?) (%0 vl_sky program))) (list shader-glsl-pair shader-msl-pair shader-spirv-pair)))
	'("marble_bake.shader" "road_bake.shader" "walls_bake.shader" "wood_bake.shader")))
(assert-list-eq "its pictures are those of space, the frame it smooths, the table of what a stuff is after them, the panels of a hull, the veins of stone, walls, a road, and wood"
	'(sky planet_map planet_info planet_cloud frame colours panels_bump marble_veins wall_sheet road_grain wood_grain)
	(map (const first) (shader-textures vl_lit)))
(assert-list-eq "and all it reads of a world is its shapes and its tree" '(nest_shapes nest_rows) (map (const first) (shader-buffers vl_lit)))

;a sheet that is laid by the world has no jump where the world goes round
(defq vl_veins (shader-vp-func (shader-load (cat +vox_root "given.shader")) 'sheet-by))
(assert-list-eq "a world that goes round is so many whole sheets of veins, one that does not has them as big as they are" '(0.0 0.0 0.0 200.0)
	(cat (map (# (defq n (/ (n2d %0) (vl_veins (const (n2d +vox_veins_big)) (n2d %0)))) (n2q (abs (- n (n2d (n2i (+ n +double_1/2))))))) '(1024 1280 50)) (list (n2q (vl_veins (const (n2d +vox_veins_big)) +double_0)))))

;the ripples of water go on as the clock does, are as they were at its end, and whole across a sheet
(defq vl_rippled (shader-vp-func (shader-load (cat +vox_root "given.shader")) 'rippled) vl_still (sk-call vl_rippled '(3.0 0.0 7.0) 0.0))
(assert-true "a quarter of a turn on they are others" (not (sk-near? vl_still (sk-call vl_rippled '(3.0 0.0 7.0) 0.25))))
(assert-true "a whole turn on, or a sheet to a side, they are the same" (every (# (sk-near? vl_still %0))
	(list (sk-call vl_rippled '(3.0 0.0 7.0) 1.0) (sk-call vl_rippled (list (n2f (+ 3 +vox_walls_big)) 0.0 7.0) 0.0) (sk-call vl_rippled (list 3.0 0.0 (n2f (- 7 +vox_walls_big))) 0.0))))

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
