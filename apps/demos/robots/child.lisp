(import "lib/gpu/vp.inc")
(import "./jobs.inc")

;a child of Robots' farm: a piece of a course made, its corners sent back as
;the shaders take them. It works ahead of need, so it gives way to the apps
;on its node
(defun main ()
	(task-band :background)
	(job-child 10000000 (lambda (msg mbox)
		(defq index (getf msg +lay_index) pieces (course-plan (slice msg +lay_name -1) (getf msg +lay_grade)))
		(mail-send (getf msg +job_reply) (cat (setf-> (str-alloc +laid_size)
				(+job_reply_key (getf msg +job_key))
				(+laid_num (getf msg +lay_num))
				(+laid_index index))
			(shader-verts-str (boxes-mesh (piece-boxes (elem-get pieces index)))))))))
