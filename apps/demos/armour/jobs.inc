;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The jobs of Armour's farm: a tile of a seed's city to make, by its
; number, its buildings as seen far off, +build_job on, those let go as
; the job's data, their numbers, or the badlands round it, +bad_job; or a
; building, by its block and its place in it, +tree_block a block: as one
; object, the top of its tree, +object_job on, or its tree's sub-objects
; as it breaks, +tree_job on. The answer is its corners as the shaders
; want them, or the sub-objects, (parts-tree-str).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")

;the most bytes of what it makes Armour keeps, lib/files/cache.inc, its
;farm's and its machines' meshes, mech.inc, the one figure for them all
(defq +cache_kept (* 1024 1024 1024))

(defq +bad_job 0x1000 +build_job 0x100 +tree_job 0x100000 +object_job 0x200000 +tree_block 256)

(structure +city_job +job_size
	(uint seed num)
	(offset data))

(structure +city_reply +job_reply_size
	(uint num)
	(offset data))
