(import "./fetch.inc")

;a child of Loom's farm of one: it fetches a zip of WADs, following where
;the address sends it, and keeps each WAD in it in the folder, written
;under another name and named a .wad only once it is whole, so a WAD the
;app finds is always all there. Its answer is how many it kept, or why
;none

(defun work (msg mbox)
	(defq resp (http-get (slice msg +loom_fetch_url -1)) why (http-why resp) count 0)
	(unless why (setq count (fetch-unpack (http-body-str resp) +loom_wad_folder)))
	(mail-send (getf msg +job_reply)
		(cat (setf-> (str-alloc +loom_fetched_size)
				(+job_reply_key (getf msg +job_key))
				(+loom_fetched_count count))
			(cond (why) ((= count 0) "no WAD in it") ("")))))

(defun main ()
	(job-child (const (* 10 +second)) work))
