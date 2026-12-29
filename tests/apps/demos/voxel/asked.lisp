;assures apps/demos/voxel/child
(report-header "Voxel: a world asked of the child that carves them")
(import "apps/demos/voxel/asked.inc")

(assert-eq "the world asked for is in the job" +vox_scene_halls (getf (carve-ask +carve_want_world +vox_scene_halls) +carve_ask_num))

;a world told of and had again by its keys, a mark in one part of it
(defq va_world (vox-world))
(buf-set (elem-get va_world +vox_part_tree) 0 +type_uint 77)
(defq va_told (carve-told +carve_want_world +vox_scene_isles va_world) va_had (carve-world va_told 3))
(assert-eq "which it was" +vox_scene_isles (getf va_told +carve_told_num))
(assert-eq "it is told in a few bytes" (+ +carve_told_parts (* +vox_part_gen +carve_part_size)) (length va_told))
(assert-list-eq "it has all its parts, and how many came before it" (list +vox_part_size 3) (list (length va_had) (elem-get va_had +vox_part_gen)))
(assert-eq "the same memory, not a copy" 77 (vox-int (elem-get va_had +vox_part_tree) 0))
(assert-list-eq "each as big as it was" (map! (const buf-size) (list va_world) +vox_part_tree +vox_part_gen)
	(map! (const buf-size) (list va_had) +vox_part_tree +vox_part_gen))
(assert-eq "one that could not be made has none" :nil (carve-world (carve-told +carve_want_world +vox_scene_isles :nil) 1))

;a child that has gone has none of what it made, and one that has is told what is on show
(defq va_makes (map (# (shader-load (cat +vox_root (first %0)))) vox_makers))
;and the child itself, where there is a GPU that can
(cond
	((= (gpu-format) +gpu_code_none) (test-skip "the child carves" "this host has no GPU"))
	((notevery (const shader-gpu-try) va_makes) (test-skip "the child carves" "this GPU's driver can not build the field in a while"))
	(:t
	(defq va_scenes (list) va_kept (list))
	(jobs-farm "apps/demos/voxel/child.lisp" (list (carve-ask +carve_want_stay +vox_scene_shapes) (carve-ask +carve_want_kernel +vox_make_marks) (carve-ask +carve_want_world +vox_scene_shapes) (carve-ask +carve_want_stay +vox_scene_shapes)) '(1) +carve_patience
		(lambda (msg jobs)
			(defq want (getf msg +carve_told_want))
			(push va_scenes want)
			(if (= want +carve_want_stay) (push va_kept (getf msg +carve_told_num)))
			(when (= want +carve_want_world)
				(defq world (carve-world msg 1))
				(assert-true "the child carves the world asked for" (and world (some! (# (/= (vox-int (elem-get world +vox_part_tree) (!)) 0)) '() :nil 0 4096))))
			(. jobs :answered msg)))
	(assert-list-eq "and answers all it is asked" (list +carve_want_world +carve_want_stay +carve_want_stay +carve_want_kernel) (sort va_scenes (const -)))
	(assert-list-eq "it says if it has the world on show, a new one that it has not" (list +vox_scene_size +vox_scene_shapes) va_kept)))
