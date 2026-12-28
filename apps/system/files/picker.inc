;;;;;;;;;;;;;
; file picker
;;;;;;;;;;;;;

(import "lib/collections/tree.inc")
(import "service/lock/app.inc")

;what the picker keeps for each user, of every app: the last file taken
;and the folders taken from, newest first
(defq +places_version 100)

(defun file-pick (reply title &optional root kinds save app names places)
	; (file-pick reply title [root kinds save app names places]) -> picker
	;the file picker opened, a window of its own, apps/system/files/child.lisp:
	;at root, a folder or a file to start at, the tree's top if not given,
	;listing the files of kinds, the ends of names as ".cwb .md", all if
	;not given; to save, a name may be one not there; app, a name the places
	;the app took files from are kept by, for the user, and shown, it opens
	;at the last if root is not said, none kept if not given; names, the app
	;opens what it is given by (name-stream), lib/files/names.inc, so the
	;objects of the store are shown too, store:path; places, a list of the
	;folders of the app's own things, shown after the tree and the user's
	;folder, the store and those last taken from. It answers the once,
	;to the mailbox reply, the path taken or "" for none, and goes. The
	;picker's task, to be told "" if it is to go before it answers
	(defq picker (open-child "apps/system/files/child.lisp" +kn_call_pin))
	;each field something, (split) leaves out an empty one: * all kinds, - no app
	(mail-send picker (cat reply title "|" (ifn root ".") "|" (if (nempty? (ifn kinds "")) kinds "*")
			"|" (if save "save" "open") "|" (if (nempty? (ifn app "")) app "-") "|" (if names "names" "-")
			"|" (if (nempty? (ifn places '())) (join places "\t") "-")))
	picker)

(defun file-places-file ()
	; (file-places-file) -> path
	(cat (get :home *env*) "places.tre"))

(defun places-load ()
	; (places-load) -> :nil | tree
	;the user's places of every app, :nil if none kept
	(defq file (file-places-file) tree (if (/= (age file) 0)
			(with-read-lock file (tree-load (file-stream file)))))
	(and tree (eql (. tree :find :version) +places_version) tree))

(defun places-of (app)
	; (places-of app) -> (last_file folder ...)
	(ifn (and app (defq tree (places-load)) (. tree :find (sym (cat ":" app)))) (list "")))

(defun file-pick-last (app)
	; (file-pick-last app) -> :nil | path
	;the last file the app took by the picker, for the user, if it is
	;there still, so it can show it again as it starts
	(and (nempty? (defq file (first (places-of app)))) (/= (age file) 0) file))

(defclass Picker (mbox) :nil
	; (Picker mbox) -> picker
	;the one picker an app has open at a time, or none, that answers to the
	;mailbox: what is asked of it may be for one thing or another
	(def this :mbox mbox :task :nil :what :nil)

	(defmethod :ask (what title &rest where)
		; (. picker :ask what title [root kinds save app names places]) -> picker
		;opened, as (file-pick) has them, for what, the one open told to go first
		(. this :close)
		(def this :what what
			:task (apply (const file-pick) (cat (list (get :mbox this) title) where)))
		this)

	(defmethod :what ()
		; (. picker :what) -> what
		;what it was last asked for
		(get :what this))

	(defmethod :took (msg)
		; (. picker :took msg) -> :nil | path
		;its answer, the mail of its mailbox: the path taken, :nil for none
		(. this :close)
		(and (nempty? (defq file (trim msg))) file))

	(defmethod :close ()
		; (. picker :close) -> picker
		;one still open goes, as the app does
		(if (defq task (get :task this)) (mail-send task ""))
		(def this :task :nil)
		this))
