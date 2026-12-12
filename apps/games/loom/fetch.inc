;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where Loom's WADs come from and are kept, and the job and the answer of
; the child that fetches them, fetch_child.lisp: Freedoom's release, a zip
; of its two games' WADs, from its project on GitHub, under its BSD
; licence, kept in the tree's downloads/freedoom/, the once.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/net/http.inc")
(import "lib/files/zip.inc")

(defq +loom_wad_folder "downloads/freedoom/"
	+loom_freedoom "https://github.com/freedoom/freedoom/releases/download/v0.13.0/freedoom-0.13.0.zip")

;the job, the address, and the answer, how many WADs were kept and, if
;none, why
(structure +loom_fetch +job_size
	(offset url))

(structure +loom_fetched +job_reply_size
	(uint count)
	(offset why))

;how many times an address that sends it on is followed
(defq +fetch_hops 5)

(defun fetch-get (url)
	; (fetch-get url) -> :nil | pmap
	;what an address gives, the body in memory, where it sends it followed
	(defq resp :nil hops 0)
	(while (and url (< hops +fetch_hops))
		(setq resp (http-get url (pmap) (memory-stream)) url :nil hops (inc hops))
		(and resp (<= 300 (pfind resp :status) 399)
			(setq url (pfind (pfind resp :headers) :location))))
	resp)

(defun fetch-unpack (data folder)
	; (fetch-unpack data folder) -> count
	;each WAD of a zip kept in the folder, by the name it has in the zip
	(defq count 0)
	(each (lambda (entry)
			(defq name (first entry) base (slice name (ifn (rfind "/" name) 0) -1)
				path (cat folder base) part (cat path ".part"))
			(when (ends-with ".wad" (to-lower base))
				(defq out (file-stream part +file_open_write) ok (zip-read data entry out))
				(setq out :nil)
				(and ok (pii-rename part path) (++ count))))
		(ifn (zip-list data) '()))
	count)
