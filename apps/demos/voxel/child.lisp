;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the child that carves Voxel's worlds, ./asked.inc. It keeps its kernels, so
; they are built the once, and the last world it made and the one on show, so
; their keys are good.
; Others of it only try the kernels, side by side
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./asked.inc")

(defun main ()
	;the worlds it has, a list of which and it, the last made at the end
	(defq worlds (list))
	(job-child +carve_idle (lambda (msg &ignore)
		(defq want (getf msg +carve_ask_want) num (getf msg +carve_ask_num) told "")
		(cond
			((= want +carve_want_world)
				(defq made (vox-world) ok (vox-carve made num))
				(setq told (carve-told want num (if ok made)))
				(if ok (push worlds (list num made))))
			((= want +carve_want_stay)
				;the rest let go of
				(setq worlds (filter (lambda ((which &ignore)) (or (= which num) (= (!) (dec (length worlds))))) worlds)
					told (carve-told want (if (some (lambda ((which &ignore)) (= which num)) worlds) num +vox_scene_size) :nil)))
			(:t (shader-gpu-try (shader-load (cat +vox_root (first (elem-get vox_makers num)))))
				(setq told (carve-told want num :nil))))
		(mail-send (getf msg +job_reply) (setf-> told (+job_reply_key (getf msg +job_key))))))
	(vox-kernels-free))
