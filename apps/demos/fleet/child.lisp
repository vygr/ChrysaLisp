(import "apps/demos/fleet/farm.inc")
(import "apps/demos/fleet/ships.inc")
(import "lib/files/cache.inc")
(import "lib/streams/nums.inc")

;a child of Fleet's farm: the ways one battery of a host, a design of
;ship or the station's docks or a spoke, may face, clear of all of the
;host, and to fire, (battery-table), seconds of work for all of a ship's,
;so shared out to the nodes. Each is kept, lib/files/cache.inc, by its
;host's name, its row and the files whose code makes the host, so it is
;made the once; a host's triangles made the once by each child, for all
;the jobs it is given
(defq hosts (map (const (lambda (&ignore) :nil)) *hosts*))

(defun make-table (key mbox at gun)
	(enum-bind +host (elem-get *hosts* at) name guns host file)
	(defq data (cache-made "fleet" (cat "battery " name " " (str gun)) (cache-imports file)
			(lambda ()
				(unless (elem-get hosts at) (elem-set hosts at (host)))
				(defq out (string-stream (cat "")))
				(write-nums out (battery-table (elem-get guns gun) (elem-get hosts at)))
				(str out))
			+cache_most)
		reply (setf-> (str-alloc +lof_reply_size)
			(+job_reply_key key)
			(+lof_reply_host at)
			(+lof_reply_gun gun)))
	(mail-send mbox (cat reply data)))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-table (getf msg +job_key) (getf msg +job_reply) (getf msg +lof_host) (getf msg +lof_gun)))))
