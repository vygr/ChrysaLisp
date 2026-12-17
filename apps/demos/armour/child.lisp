(import "lib/task/jobs.inc")
(import "lib/gpu/vp.inc")
(import "lib/files/cache.inc")
(import "./buildings.inc")
(import "./jobs.inc")

;a child of Armour's farm: it makes a tile of the city of a seed, city.inc,
;or its buildings, buildings.inc, as seen far off, or a block's buildings
;near, their kit, or the badlands round it, its corners as the shaders want them, and sends
;them back. Each is kept, lib/files/cache.inc, by its seed and number, and
;the files whose code makes them, this file and all it imports, so each is
;made the once, Armour keeping +cache_kept bytes of them
(defq +cache_kept (* 1024 1024 1024))

(defun tile-made (seed k)
	; (tile-made seed k) -> str
	;tile k of the city of a seed, or its buildings, or its badlands, as sent
	(shader-verts-str (cond
		((= k +bad_job) (city-badlands seed))
		((>= k +kit_job) (city-block-kit (city-plan seed) (- k +kit_job)))
		((>= k +build_job) (city-buildings (city-plan seed) (- k +build_job)))
		((city-tile (city-plan seed) k)))))

(defun make-tile (key mbox seed k)
	(defq made (cache-made "armour" (cat "tile " (str seed) " " (str k))
			(cache-imports "apps/demos/armour/child.lisp") (# (tile-made seed k)) +cache_kept)
		reply (setf-> (str-alloc +city_reply_size)
			(+job_reply_key key)
			(+city_reply_seed seed)
			(+city_reply_num k)))
	(mail-send mbox (cat reply made)))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-tile (getf msg +job_key) (getf msg +job_reply)
				(getf msg +city_job_seed) (getf msg +city_job_num)))))
