(report-header "Voxel's names: the shaders have them as Lisp does")

(import "././gpu/shaders/shade_kit.inc")
(import "lib/nest/lit_names.inc")

(assert-true "there is room in their table for all the stuffs there are" (<= +vox_mat_size +vox_mats))
(assert-list-eq "the shaders have them as Lisp does" (list +vox_lamp_reach +vox_mat_lit +vox_mat_opal +vox_finish_wood +vox_look_plain +vox_gloss_at)
	(sk-numbers "lib/nest/lit_names.inc" '("+vox_lamp_reach" "+vox_mat_lit" "+vox_mat_opal" "+vox_finish_wood" "+vox_look_plain" "+vox_gloss_at")
		"tests/scratch/vox_names.shader"))
