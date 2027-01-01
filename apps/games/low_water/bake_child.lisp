(import "lib/files/cache.inc")
(import "lib/collections/tree.inc")
(import "./fetch.inc")
(import "./bake.inc")

;a child of Low Water's farm of one: a sector, by its name, baked out of the
;text that was fetched, and kept, so it is made the once

;the bytes of all that is kept
(defq +bake_most (* 64 1024 1024))

(defun sector-str (name)
	; (sector-str name) -> str
	(defq out (string-stream (cat "")))
	(tree-save out (bake-sector (plan-make (source-find (source-sectors (load (fetch-path +fetch_game))) name))))
	(str out))

(defun work (msg mbox)
	(defq name (slice msg +bake_ask_name -1))
	(mail-send (getf msg +job_reply)
		(cat (setf-> (str-alloc +bake_told_size) (+job_reply_key (getf msg +job_key)))
			(cache-made "low_water" (cat name " " (second +fetch_game)) (cache-imports "apps/games/low_water/bake.inc")
				(lambda () (sector-str name)) +bake_most))))

(defun main ()
	(task-band :background)
	(job-child (const (* 10 +second)) work))
