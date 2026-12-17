(import "lib/math/scene.inc")
(import "./craft.inc")

;a child of Flight's farm: it makes a part of a craft, the corners of its
;form, and sends them back as the shaders want them, a vertex where it is
;and its normal, smooth or of its face as the form makes them. Each is
;kept, lib/files/cache.inc, by its form and the files whose code makes it,
;(part-sources), so it is made the once, Flight keeping +cache_kept bytes
;of them
(defq +cache_kept (* 64 1024 1024))

;the part's number is part, not num: a field made in this call assembles
;its native code the first time, and the assembler calls (num), which a
;local num of this call would be found as first, our scope being dynamic
(defun make-part (key mbox part flat command)
	(defq verts (cache-made "flight" (cat "part " command) (part-sources "apps/demos/flight/child.lisp" command)
			(# (shader-verts-str (exec (first (read (string-stream command)))))) +cache_kept)
		reply (setf-> (str-alloc (+ +part_reply_size (length verts)))
			(+job_reply_key key)
			(+part_reply_num part)))
	(mail-send mbox (cat (slice reply 0 +part_reply_size) verts)))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-part (getf msg +job_key) (getf msg +job_reply)
				(getf msg +part_num) (/= (getf msg +part_flat) 0) (slice msg +part_command -1)))))
