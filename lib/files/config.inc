;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; An app's settings, what a user chose and made, kept from one run to the
; next in a .tre of the user's home, docs/ai_digest/app_configuration.md.
; The app says its defaults, the version of their shape and its file; these
; read and write the file under the lock service, and lay what was kept over
; the defaults, the migration method: a key added since has its default, one
; no longer used is passed over.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././collections/tree.inc")
(import "service/lock/app.inc")

;module
(env-push)

(defun config-kept (file version defaults)
	; (config-kept file version defaults) -> emap
	;the defaults, an Emap, with what was kept in file laid over them but
	;its :version. A file of a later version than this, from a newer copy,
	;or older than +config_since, of the .tre encoding before, or none, or
	;one that does not read, edited by hand and broken, gives the defaults
	(defq old :nil)
	(with-read-lock file (catch (setq old (tree-load (file-stream file))) :t))
	(and old (find :hmap (type-of old))
		(<= +config_since (ifn (. old :find :version) 0) version)
		(. old :each (lambda (key val)
			(unless (eql key :version) (. defaults :insert key val)))))
	defaults)

(defun config-keep (file config)
	; (config-keep file config) -> config
	;the settings written to file, for (config-kept) the next run
	(with-write-lock file
		(tree-save (file-stream file +file_open_write) config))
	config)

;module
(export-symbols '(config-kept config-keep))
(env-pop)
