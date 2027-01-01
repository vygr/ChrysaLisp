(import "lib/net/http.inc")
(import "lib/crypto/sha256.inc")
(import "./fetch.inc")

;a child of Low Water's farm of one: it fetches a file and keeps it, written
;under another name and given its own only once it is known to be all
;there, by its hash. Its answer is why it was not kept, or nothing

(defun fetch-keep (name hash)
	; (fetch-keep name hash) -> why
	(defq resp (http-get (cat +fetch_from name)) why (http-why resp))
	(cond
		(why)
		((nql (to-lower (hex-encode (sha256 (defq data (http-body-str resp))))) hash) "it came cut short, or changed")
		(:t (defq file (fetch-path (list name hash)) part (cat file ".part"))
			(save data part)
			(pii-rename part file)
			"")))

(defun work (msg mbox)
	(mail-send (getf msg +job_reply)
		(cat (setf-> (str-alloc +fetch_told_size) (+job_reply_key (getf msg +job_key)))
			(fetch-keep (slice msg +fetch_ask_name -1) (slice msg +fetch_ask_hash +fetch_ask_name)))))

(defun main ()
	(task-band :background)
	(job-child (const (* 10 +second)) work))
