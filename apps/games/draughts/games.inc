;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Draughts, games from elsewhere: the Open Checkers Archive, had the once and
; kept, and those of it a player is in. All of it is for a task of its own,
; (task-away), so the window goes on.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/games.inc")
(import "lib/files/zip.inc")
(import "lib/net/http.inc")

;module
(env-push)

(defq +archive_url "https://www.fierz.ch/OCA_2.0.zip" +archive_name "OCA_2.0.pdn" +archive_file "downloads/draughts/OCA_2.0.pdn"
	;no more of it than this are listed
	+archive_most 1000)

(defun archive-fetch ()
	; (archive-fetch) -> :nil | why
	;the archive fetched and unpacked, or why it is not there
	(ensure-net-service)
	(defq resp (http-get +archive_url) why (http-why resp))
	(unless why
		(defq data (http-body-str resp) entry (zip-find (ifn (zip-list data) (list)) +archive_name) out (string-stream (cat "")))
		(if (and entry (zip-read data entry out))
			(progn
				;whole or not at all, as it may be read meanwhile
				(save (str out) (defq part (cat +archive_file ".part")))
				(pii-rename part +archive_file))
			(setq why "the archive is not as it was")))
	why)

(defun archive-games (player)
	; (archive-games player) -> (file games why)
	;those of the archive a player is in, or the first of all of them for no name
	(defq why (if (= (age +archive_file) 0) (archive-fetch)) games (if why (list) (games-list +archive_file player +archive_most)))
	(list +archive_file games (cond (why) ((empty? games) (cat "none of " player "'s")))))

;module
(export-symbols '(archive-games))
(env-pop)
