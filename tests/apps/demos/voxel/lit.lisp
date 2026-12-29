(report-header "Voxel's shaders: each in every language a GPU is given, and what a place gives back of a light")

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/grid.inc")

(defq vl_lit (shader-load (cat +vox_root "lit.shader")) vl_sky (shader-load (sk-file "sky_vertex")))
(assert-true "the frame's shader has a text for each" (every (# (every (const nempty?) (%0 vl_sky vl_lit)))
	(list shader-glsl-pair shader-msl-pair shader-spirv-pair)))
(assert-true "and so has each kernel" (every (lambda ((file &ignore))
		(defq program (shader-load (cat +vox_root file)))
		(and (nempty? (shader-msl-kernel program)) (nempty? (shader-spirv-kernel program))))
	vox_makers))
(assert-list-eq "its pictures are the maps, and the table of what a colour is of after them" '(voxels cells inks leans lamps colours)
	(map (const first) (shader-textures vl_lit)))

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
