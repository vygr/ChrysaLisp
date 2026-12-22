;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, what the app and the children of its farm, ./child.lisp, share:
; the jobs it gives them and their answers, and how much of cache/fleet/
; is kept, the same at every call that keeps a thing there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")

;the bytes of cache/fleet/ kept at most, lib/files/cache.inc
(defq +cache_most (* 256 1024 1024))

;a job: the ways one battery of a design of ship may face, the design,
;+ship of ./ships.inc, and its row of the design's table, (battery-table)
(structure +lof +job_size
	(uint ship gun))

;its answer: the design and the row, and its tables, the bytes of their
;doubles
(structure +lof_reply +job_reply_size
	(uint ship gun)
	(offset data))
