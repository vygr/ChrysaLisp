;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the child that carves Voxel's worlds, ./asked.inc. It keeps its kernels, so
; they are built the once, and the last world it made, so its keys are good.
; Others of it only try the kernels, side by side
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./asked.inc")

(defun main ()
	(defq world :nil)
	(job-child +carve_idle (lambda (msg &ignore)
		(defq want (getf msg +carve_ask_want) num (getf msg +carve_ask_num) told "")
		(cond
			((= want +carve_want_world)
				(defq made (vox-world) ok (vox-carve made num))
				(setq told (carve-told want num (if ok made)))
				(if ok (setq world made)))
			(:t (if (= want +carve_want_kernel) (shader-gpu-try (shader-load (cat +vox_root (first (elem-get vox_makers num))))))
				(setq told (carve-told want num :nil))))
		(mail-send (getf msg +job_reply) (setf-> told (+job_reply_key (getf msg +job_key))))))
	(vox-kernels-free))
