(import "./asked.inc")
(import "lib/files/cache.inc")

;the most bytes of levels kept, some two hundred stacks of the largest, the
;least lately played let go of first
(defq +levels_kept 0x1000000)

(defun level-kept (name grade index)
	; (level-kept name grade index) -> str
	;a level of a stack, made the once and kept, under cache/worlds/, till
	;the code that makes it is changed: a stack played before is there at once
	(cache-made "worlds" (cat "level " (str grade) " " (str index) " " (rnd-name-key name))
		(cache-imports "apps/demos/worlds/asked.inc") (# (asked-level name grade index)) +levels_kept))

;a child of Worlds' farms, that does what ./asked.inc asks. A level is made
;in the background, ahead of need, so it gives way to the play; what is
;asked of the play is waited for, and gives way to nothing
(defun main ()
	(task-band :background)
	(job-child (const (* 10 +second)) (lambda (msg mbox)
		(task-band (if (= (getf msg +ask_want) +want_way) :app :background))
		(mail-send (getf msg +job_reply) (asked-done msg level-kept)))))
