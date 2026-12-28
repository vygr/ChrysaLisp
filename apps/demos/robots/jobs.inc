;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what Robots asks of its farm, ./child.lisp, and is answered, a +work each. The
; field of fire of the guns of one of the crew, or of a drone's, asked for by
; which it is and what weapons it has, (arms-ways). And a piece of a
; course made, asked for by the course's name and grade and which it is of
; it, as a child plans the course for itself, or the battle ground, by its +mode,
; (ground-plan). num is the app's own number for the course, given back, so a piece of one that has been left
; is known.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "./arena.inc")

(enums +work 0
	(enum course arms))

(structure +farm_ask +job_size
	(uint work))
(structure +farm_told +job_reply_size
	(uint work))
(structure +lay +farm_ask_size
	(uint num mode grade index)
	(offset name))
(structure +laid +farm_told_size
	(uint num index)
	(offset verts))
;which asking it is of, and which of it, both given back; one of the crew, a +crew, or +crew_size
;a drone; and its weapons, a byte each, none its own
(structure +arm_ask +farm_ask_size
	(uint num index kind)
	(offset weapons))
(structure +arm_told +farm_told_size
	(uint num index)
	(offset ways))
