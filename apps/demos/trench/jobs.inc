;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The jobs of Trench's farm: a chunk of a seed's trench to make, its
; number, 0 to +ring_chunks, or a part, +part, and the answer, its
; corners as the shaders want them; a chunk's its own, so many bytes,
; split, then those of the buildings beside it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")

;the parts, numbered on from the chunks, each a job's number and its
;mesh's: those of the seed's trench, the spokes' shafts and the hub, and
;those kept from trench to trench, the turret's base and head, the
;fighter and the rocks, +rocks of them
(defq +rocks 3)
(enums +part +ring_chunks
	(group seeded
		(erange shaft +spokes)
		(enum hub))
	(group kept
		(group turret
			(enum turret_base turret_head))
		(enum fighter)
		(erange rock +rocks)))

(structure +chunk +job_size
	(uint seed num))

(structure +chunk_reply +job_reply_size
	(uint seed num split)
	(offset data))
