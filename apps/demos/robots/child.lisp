(import "lib/gpu/vp.inc")
(import "lib/files/cache.inc")
(import "lib/streams/nums.inc")
(import "./jobs.inc")
(import "./arms.inc")

;the bytes the fields of fire may take, in a folder of their own, so that none
;of what the school keeps in cache/robots goes to make room
(defq +arms_most (* 4 1024 1024))

(defun piece-make (msg)
	; (piece-make msg) -> str
	;a piece of a course, its corners as the shaders take them
	(defq index (getf msg +lay_index) pieces (ground-plan (getf msg +lay_mode) (slice msg +lay_name -1) (getf msg +lay_grade)))
	(cat (setf-> (str-alloc +laid_size)
			(+farm_told_work +work_course)
			(+job_reply_key (getf msg +job_key))
			(+laid_num (getf msg +lay_num))
			(+laid_index index))
		(shader-verts-str (boxes-mesh (piece-boxes (elem-get pieces index))))))

(defun arms-make (msg)
	; (arms-make msg) -> str
	;the fields of fire of one of the crew, or a drone's, (arms-ways), kept, as they
	;are the most of what is made before the app can start
	(defq kind (getf msg +arm_ask_kind) weapons (map! (const code) (list msg) +arm_ask_weapons -1) weapons (if (nempty? weapons) weapons))
	(cat (setf-> (str-alloc +arm_told_size)
			(+farm_told_work +work_arms)
			(+job_reply_key (getf msg +job_key))
			(+arm_told_num (getf msg +arm_ask_num))
			(+arm_told_index (getf msg +arm_ask_index)))
		(cache-made "robots_arms" (cat "arms " (str kind) " " (str weapons)) (cache-imports "apps/demos/robots/arms.inc")
			(lambda ()
				(defq out (string-stream (cat "")))
				(write-nums out (arms-ways kind weapons))
				(str out))
			+arms_most)))

;a child of Robots' farm, ./jobs.inc. It works ahead of need, so it gives way to
;the apps on its node
(defun main ()
	(task-band :background)
	(job-child (const (* 10 +second)) (lambda (msg mbox)
		(mail-send (getf msg +job_reply) (if (= (getf msg +farm_ask_work) +work_arms) (arms-make msg) (piece-make msg))))))
