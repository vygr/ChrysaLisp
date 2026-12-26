;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what Robots asks of its farm, ./child.lisp, and is answered: a piece of a
; course made, asked for by the course's name and grade and which it is of
; it, as a child plans the course for itself, (course-plan). num is the app's
; own number for the course, given back, so a piece of one that has been left
; is known.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "./course.inc")

(structure +lay +job_size
	(uint num grade index)
	(offset name))
(structure +laid +job_reply_size
	(uint num index)
	(offset verts))
