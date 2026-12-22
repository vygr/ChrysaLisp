(import "apps/demos/fleet/farm.inc")
(import "apps/demos/fleet/ships.inc")
(import "lib/files/cache.inc")
(import "lib/streams/nums.inc")

;a child of Fleet's farm: the ways one battery of a design of ship may
;face, clear of all of the ship, and to fire, (battery-table), seconds of
;work for all of a ship's, so shared out to the nodes. Each is kept,
;lib/files/cache.inc, by its design, its row and the files whose code
;makes the design, so it is made the once; a design's triangles, its
;host, made the once by each child, for all the jobs it is given
(defq hosts (map (const (lambda (&ignore) :nil)) *designs*))

(defun make-table (key mbox ship gun)
	(enum-bind +design (elem-get *designs* ship) name guns host file)
	(defq data (cache-made "fleet" (cat "battery " name " " (str gun)) (cache-imports file)
			(lambda ()
				(unless (elem-get hosts ship) (elem-set hosts ship (host)))
				(defq out (string-stream (cat "")))
				(write-nums out (battery-table (elem-get guns gun) (elem-get hosts ship)))
				(str out))
			+cache_most)
		reply (setf-> (str-alloc +lof_reply_size)
			(+job_reply_key key)
			(+lof_reply_ship ship)
			(+lof_reply_gun gun)))
	(mail-send mbox (cat reply data)))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-table (getf msg +job_key) (getf msg +job_reply) (getf msg +lof_ship) (getf msg +lof_gun)))))
