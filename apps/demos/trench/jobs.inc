;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The jobs of Trench's farm: a chunk of a seed's trench to make, or a
; spoke's shaft, +shaft_job and its number, the hub, +hub_job, a turret's
; base or head, +turret_job and 0 or 1, a fighter, +fighter_job, or a
; rock, +rock_job and which, and the answer, its corners as the shaders
; want them; a chunk's its own, so many bytes, split, then those of the
; buildings beside it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")

(defq +shaft_job 0x1000 +hub_job 0x2000 +turret_job 0x3000 +fighter_job 0x5000 +rock_job 0x6000)

(structure +chunk +job_size
	(uint seed num))

(structure +chunk_reply +job_reply_size
	(uint seed num split)
	(offset data))
