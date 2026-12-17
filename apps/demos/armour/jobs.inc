;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The jobs of Armour's farm: a tile of a seed's city to make, by its
; number, or the badlands round it, +bad_job, and the answer, its corners
; as the shaders want them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")

(defq +bad_job 0x1000)

(structure +city_job +job_size
	(uint seed num))

(structure +city_reply +job_reply_size
	(uint seed num)
	(offset data))
