;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The jobs of Armour's farm: a tile of a seed's city to make, by its
; number, its buildings, +build_job on, a block's buildings near, their
; kit, +kit_job on, or the badlands round it, +bad_job, and the answer,
; its corners as the shaders want them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")

(defq +bad_job 0x1000 +build_job 0x100 +kit_job 0x400)

(structure +city_job +job_size
	(uint seed num))

(structure +city_reply +job_reply_size
	(uint seed num)
	(offset data))
